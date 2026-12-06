(* server.ml: a small hand-written HTTP/1.1 front end on Lwt_io, so the only
   dependencies are lwt.unix and yojson. POST /rpc takes the JSON messages; any
   GET serves a static file (index.html, main.bc.js, css) from static_dir. Not
   supported on purpose: keep-alive, chunked bodies, TLS. *)
open Lwt.Infix

let port = 8080
let num_players = 4
let round_delay = 3.0 (* seconds the finished round stays on screen *)

(* ---------- game state ---------- *)

type game = {
  state : Whist.Model.state;
  names : string list;
  moves_in_round : int;
  rounds_done : int;
  round_ends_at : float option;
      (* Some t: end_round done, new_round due at time t *)
  over : bool;
}

type server =
  | Lobby of string list (* names of the players seated so far, in seat order *)
  | Playing of game

let new_game ~seed names =
  {
    state = Whist.Model.init (Random.State.make [| seed |]);
    names;
    moves_in_round = 0;
    rounds_done = 0;
    round_ends_at = None;
    over = false;
  }

let valid_pid pid = pid >= 0 && pid < num_players

let resp code message =
  Whist.Comms.play_resp_son_to_yojson { Whist.Comms.code; message }

let legal_cards game pid =
  if game.over || game.round_ends_at <> None then []
  else
    let player = Whist.Model.get_player_by_id game.state pid in
    Whist.Model.list_of_hand
      (Whist.Model.get_player_view game.state player).pi_current_cards
    |> List.filter (fun card ->
        try Whist.Model.valid_move game.state player card
        with
        | Whist.Exceptions.OutOfOrder
        | Whist.Exceptions.CardNotHeld
        | Whist.Exceptions.IllegalCard
        ->
          false)
    |> List.map Whist.Card.string_of_card

let state_for_player (game : game) (pid : int) : Whist.Comms.state_son =
  let p =
    Whist.Model.get_player_view game.state
      (Whist.Model.get_player_by_id game.state pid)
  in
  let round_over = game.round_ends_at <> None || game.over in
  {
    Whist.Comms.game_started = true;
    round_over;
    game_over = game.over;
    trump = Whist.Card.string_of_suit p.pi_trump false;
    player_hand =
      List.map Whist.Card.string_of_card
        (Whist.Model.list_of_hand p.pi_current_cards);
    table =
      List.init 4 (fun uid ->
          Option.map Whist.Card.string_of_card
            (Whist.Model.array_of_table p.pi_table).(uid));
    current_suit =
      Option.map (fun s -> Whist.Card.string_of_suit s false) p.pi_current_suit;
    legal_cards = legal_cards game pid;
    hand_sizes =
      List.init 4 (fun uid ->
          List.length (Whist.Model.list_of_hand
            (Whist.Model.get_player_view game.state
               (Whist.Model.get_player_by_id game.state uid))
              .pi_current_cards));
    names = game.names;
    round_number = p.pi_round_number;
    current_player = p.pi_current_player;
    team_0_score = fst (Whist.Model.get_team_scores game.state);
    team_1_score = snd (Whist.Model.get_team_scores game.state);
    round_winner =
      (if round_over then Whist.Model.get_round_winner game.state else -1);
  }

let lobby_state names : Whist.Comms.state_son =
  {
    Whist.Comms.game_started = false;
    round_over = false;
    game_over = false;
    trump = "";
    player_hand = [];
    table = [ None; None; None; None ];
    current_suit = None;
    legal_cards = [];
    hand_sizes = [ 0; 0; 0; 0 ];
    names;
    round_number = 0;
    current_player = -1;
    team_0_score = 0;
    team_1_score = 0;
    round_winner = -1;
  }

(* ---------- applying a move ---------- *)

let attempt_move game (m : Whist.Comms.play_card_son) : game * Yojson.Safe.t =
  if game.over then (game, resp 403 "Game is over")
  else if game.round_ends_at <> None then
    (game, resp 403 "The round is ending, wait for the next")
  else
    try
      let player = Whist.Model.get_player_by_id game.state m.Whist.Comms.me in
      let card = Whist.Card.card_of_string m.Whist.Comms.card in
      if Whist.Model.valid_move game.state player card then begin
        let game =
          {
            game with
            state = Whist.Model.make_move game.state player card;
            moves_in_round = game.moves_in_round + 1;
          }
        in
        let game =
          if game.moves_in_round = 4 then
            (* first half of the ending: end_round now, new_round later *)
            let rounds_done = game.rounds_done + 1 in
            let last = rounds_done = 13 in
            {
              game with
              state = Whist.Model.end_round game.state;
              moves_in_round = 0;
              rounds_done;
              round_ends_at =
                (if last then None
                 else Some (Unix.gettimeofday () +. round_delay));
              over = last;
            }
          else game
        in
        (game, resp 200 "Card played")
      end
      else (game, resp 401 "Not a valid move")
    with
    | Whist.Exceptions.OutOfOrder -> (game, resp 403 "It is not your turn")
    | Whist.Exceptions.CardNotHeld -> (game, resp 403 "You do not own that card")
    | Whist.Exceptions.IllegalCard ->
        (game, resp 403 "You must play a card with the current suit in play")
    | Failure _ | Invalid_argument _ | Whist.Exceptions.MalformedCard _ ->
        (game, resp 403 "Your card is malformed")

(* Second half of the ending: reset the table for the next round. *)
let finish_round game =
  { game with state = Whist.Model.new_round game.state; round_ends_at = None }

let expire_round game =
  match game.round_ends_at with
  | Some t when Unix.gettimeofday () >= t -> finish_round game
  | _ -> game

(* ---------- request handling (transport independent) ---------- *)

let handle_json ~seed (srv : server) (json : Yojson.Safe.t) :
    server * (Yojson.Safe.t, string) result =
  match srv with
  | Lobby names -> (
      match Whist.Comms.join_son_of_yojson json with
      | Ok { Whist.Comms.name } ->
          let pid = List.length names in
          let names = names @ [ name ] in
          let srv =
            if List.length names = num_players then
              Playing (new_game ~seed names)
            else Lobby names
          in
          ( srv,
            Ok (Whist.Comms.get_pid_son_to_yojson { Whist.Comms.your_id = pid })
          )
      | Error _ -> (
          match Whist.Comms.req_son_of_yojson json with
          | Ok { Whist.Comms.player_id }
            when player_id >= 0 && player_id < List.length names ->
              (srv, Ok (Whist.Comms.state_son_to_yojson (lobby_state names)))
          | Ok _ -> (srv, Error "unassigned player id")
          | Error _ -> (
              match Whist.Comms.play_card_son_of_yojson json with
              | Ok _ -> (srv, Ok (resp 403 "The game has not started"))
              | Error _ -> (srv, Error "unrecognized request"))))
  | Playing game -> (
      let game = expire_round game in
      match Whist.Comms.play_card_son_of_yojson json with
      | Ok m ->
          let game, r =
            if valid_pid m.Whist.Comms.me then attempt_move game m
            else (game, resp 401 "Unknown player id")
          in
          (Playing game, Ok r)
      | Error _ -> (
          match Whist.Comms.req_son_of_yojson json with
          | Ok { Whist.Comms.player_id } when valid_pid player_id ->
              ( Playing game,
                Ok
                  (Whist.Comms.state_son_to_yojson
                     (state_for_player game player_id)) )
          | Ok _ -> (Playing game, Error "unknown player id")
          | Error _ -> (
              match Whist.Comms.join_son_of_yojson json with
              | Ok _ -> (Playing game, Error "game is full")
              | Error _ -> (Playing game, Error "unrecognized request"))))

(* ---------- HTTP ---------- *)

let max_body = 65_536 (* bytes; real messages are well under 1 KB *)
let request_timeout = 10.0 (* seconds; drops idle or stalled connections *)

let status_text = function
  | 200 -> "OK"
  | 400 -> "Bad Request"
  | 403 -> "Forbidden"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | 413 -> "Payload Too Large"
  | _ -> "Internal Server Error"

(* Always one response per connection, then close. *)
let respond oc ~status ?(content_type = "text/plain; charset=utf-8") body =
  Lwt_io.write oc
    (Printf.sprintf
       "HTTP/1.1 %d %s\r\n\
        Content-Type: %s\r\n\
        Content-Length: %d\r\n\
        Cache-Control: no-store\r\n\
        Connection: close\r\n\
        \r\n"
       status (status_text status) content_type (String.length body))
  >>= fun () ->
  Lwt_io.write oc body >>= fun () -> Lwt_io.flush oc

let strip_cr s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = '\r' then String.sub s 0 (n - 1) else s

(* Reads header lines up to the blank line. Names are lowercased. *)
let read_headers ic =
  let rec go acc count =
    if count > 100 then Lwt.fail_with "too many headers"
    else
      Lwt_io.read_line ic >>= fun line ->
      let line = strip_cr line in
      if line = "" then Lwt.return acc
      else
        match String.index_opt line ':' with
        | None -> go acc (count + 1)
        | Some i ->
            let k =
              String.lowercase_ascii (String.trim (String.sub line 0 i))
            in
            let v =
              String.trim (String.sub line (i + 1) (String.length line - i - 1))
            in
            go ((k, v) :: acc) (count + 1)
  in
  go [] 0

let content_type_of path =
  match Filename.extension path with
  | ".html" -> "text/html; charset=utf-8"
  | ".js" -> "application/javascript; charset=utf-8"
  | ".css" -> "text/css; charset=utf-8"
  | ".json" -> "application/json"
  | ".svg" -> "image/svg+xml"
  | ".png" -> "image/png"
  | ".jpg" | ".jpeg" -> "image/jpeg"
  | ".ico" -> "image/x-icon"
  | ".woff2" -> "font/woff2"
  | _ -> "application/octet-stream"

(* Lwt_io.read ~count returns whatever has arrived so far, which can be less
   than [n] if the body is split across packets; this waits for all [n]. *)
let read_exactly ic n =
  let buf = Bytes.create n in
  Lwt_io.read_into_exactly ic buf 0 n >|= fun () -> Bytes.unsafe_to_string buf

let contains_dotdot s =
  let n = String.length s in
  let rec go i =
    i + 1 < n && ((s.[i] = '.' && s.[i + 1] = '.') || go (i + 1))
  in
  go 0

let serve_static oc ~static_dir path =
  let rel = if path = "/" then "/index.html" else path in
  if
    contains_dotdot rel || String.contains rel '\\'
    || String.contains rel '\000'
  then respond oc ~status:403 "forbidden"
  else
    Lwt.catch
      (fun () ->
        Lwt_io.with_file ~mode:Lwt_io.input (static_dir ^ rel) Lwt_io.read
        >|= Option.some)
      (fun _ -> Lwt.return_none)
    >>= function
    | Some body ->
        respond oc ~status:200 ~content_type:(content_type_of rel) body
    | None -> respond oc ~status:404 "not found"

let handle_rpc ~seed (server : server ref) oc body =
  match Yojson.Safe.from_string body with
  | exception Yojson.Json_error msg ->
      respond oc ~status:400 ("bad json: " ^ msg)
  | json -> (
      match handle_json ~seed !server json with
      | srv, Ok j ->
          server := srv;
          respond oc ~status:200 ~content_type:"application/json"
            (Yojson.Safe.to_string j)
      | srv, Error msg ->
          server := srv;
          respond oc ~status:400 msg
      | exception exn ->
          (* leave the game untouched if something unexpected is raised *)
          Lwt_io.eprintlf "Request failed: %s" (Printexc.to_string exn)
          >>= fun () -> respond oc ~status:500 "internal error")

let route ~static_dir ~seed server ic oc meth target headers =
  let path =
    match String.index_opt target '?' with
    | Some i -> String.sub target 0 i
    | None -> target
  in
  match (meth, path) with
  | "POST", "/rpc" -> (
      match
        Option.bind (List.assoc_opt "content-length" headers) int_of_string_opt
      with
      | None -> respond oc ~status:400 "missing or bad Content-Length"
      | Some n when n < 0 || n > max_body ->
          respond oc ~status:413 "body too large"
      | Some n ->
          read_exactly ic n >>= fun body -> handle_rpc ~seed server oc body)
  | "GET", _ -> serve_static oc ~static_dir path
  | _ -> respond oc ~status:405 "method not allowed"

(* One Lwt thread per connection, so an idle connection (browsers open spare
   ones) can never block the others. Safe without locks: handle_json is
   synchronous, so the game ref is never touched mid-update. *)
let handle_connection ~static_dir ~seed server ic oc =
  Lwt.catch
    (fun () ->
      Lwt_unix.with_timeout request_timeout (fun () ->
          Lwt_io.read_line ic >>= fun line ->
          match String.split_on_char ' ' (strip_cr line) with
          | [ meth; target; _version ] ->
              read_headers ic >>= fun headers ->
              route ~static_dir ~seed server ic oc meth target headers
          | _ -> respond oc ~status:400 "bad request line"))
    (function
      | Lwt_unix.Timeout | End_of_file | Unix.Unix_error _ -> Lwt.return_unit
      | exn -> Lwt_io.eprintlf "Connection error: %s" (Printexc.to_string exn))

(* ---------- main ---------- *)

let run ?(static_dir = "public") seed =
  (* a client that disconnects mid-reply must not kill the server *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let server = ref (Lobby []) in
  Lwt_main.run
    ( Lwt_io.establish_server_with_client_address
        (Unix.ADDR_INET (Unix.inet_addr_any, port))
        (fun _addr (ic, oc) -> handle_connection ~static_dir ~seed server ic oc)
    >>= fun _server ->
      Lwt_io.printlf "Whist server on http://0.0.0.0:%d, waiting for %d players"
        port num_players
      >>= fun () -> fst (Lwt.wait ()) )
