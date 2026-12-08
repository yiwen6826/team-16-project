(* server.ml: a small hand-written HTTP/1.1 front end on Lwt_io, so the only
   dependencies are lwt.unix and yojson. POST /rpc takes the JSON messages; any
   GET serves a static file (index.html, main.bc.js, css) from static_dir. Not
   supported on purpose: keep-alive, chunked bodies, TLS.

   If the lobby is not full [lobby_timeout] seconds after the first player
   joins, the empty seats are played by bots. The lobby's "smart bots" setting
   picks Bot.counting_move (true, the default) or Bot.next_move (false). *)
open Lwt.Infix
open Whist

let () = Random.self_init ()
let port = 8080
let num_players = 4
let round_delay = 3.0 (* seconds the finished round stays on screen *)
let lobby_timeout = 120.0 (* seconds after the first join before bots fill in *)
let tick_interval = 0.2 (* seconds between bot / timer checks *)

let rank_arr =
  [|
    "Emperor";
    "Empress";
    "King";
    "Queen";
    "Grand Duke";
    "Grand Duchess";
    "Duke";
    "Duchess";
    "Prince";
    "Princess";
    "Marquess";
    "Marchioness";
    "Earl";
    "Countess";
    "Viscount";
    "Viscountess";
    "Baron";
    "Baroness";
    "Baronet";
    "Lord";
    "Lady";
    "Sir";
    "Dame";
    "Peasant";
    "Tovarisch";
    "Czar";
    "Czarina";
    "Tsarevich";
    "Tsarevna";
    "Chairman";
  |]

(** DELETE [ "Plants and Sciences Building" ] after testing use *)
let name_arr =
  [|
    "Keeton";
    "Bethe";
    "Rose";
    "Becker";
    "Cook";
    "Cascadilla";
    "Risley";
    "Mary Donlon";
    "Ginsburg";
    "Morrison";
    "Teagle";
    "Bailey";
    "Kennedy";
    "Plants and Sciences Building";
    "Baker";
    "Klarman";
    "Goldwin-Smith";
    "Hu Shih";
    "Durak";
    "Hollister";
    "Court";
    "Kay";
    "Bauer";
    "Ganędagǫ";
    "Akwe:kon";
    "Ujamaa";
    "Jameson";
    "Lynah";
  |]

(* ---------- game state ---------- *)

type lobby_player = {
  join_id : int;
  name : string;
}

type game = {
  state : Model.state;
  seats : lobby_player option array;
  names : string list; (* seat-indexed, bots included *)
  bots : int list; (* seats played by the server *)
  bot_mode : int;
  (* 0: Bot.next_move, 1: Bot.smart_move, 2: Bot.counting_move *)
  replaced : int list;
      (* seats humans left mid-game; always played by classic bots *)
  moves_in_round : int;
  rounds_done : int;
  round_ends_at : float option;
      (* Some t: end_round done, new_round due at time t *)
  over : bool;
  memories : Bot.memory array; (* one per seat; updated after each trick *)
}

type lobby = {
  seats : lobby_player option array;
  next_join_id : int; (* Reusing a seat never reuses its previous join ID. *)
  first_join_at : float option;
  bot_mode : int; (* chosen in the lobby by any seated player *)
}

type server =
  | Lobby of lobby
  | Playing of game

(** make new game (basiscally init function) *)
let new_game ~seed ~seats ~bots ~bot_mode names =
  {
    state = Model.init (Random.State.make [| seed |]);
    seats;
    names;
    bots;
    bot_mode;
    replaced = [];
    moves_in_round = 0;
    rounds_done = 0;
    round_ends_at = None;
    over = false;
    memories = Array.make num_players Bot.empty_memory;
  }

(** create random fun bot name *)
let bot_name seat =
  Printf.sprintf "%s %s"
    rank_arr.(Random.int (Array.length rank_arr))
    name_arr.(Random.int (Array.length name_arr))

(** set up bots if needed and set up players *)
let start_game ~seed (lobby : lobby) =
  let names =
    Array.mapi
      (fun seat -> function
        | Some player -> player.name
        | None -> bot_name seat)
      lobby.seats
    |> Array.to_list
  in
  let bots =
    List.init num_players Fun.id
    |> List.filter (fun seat -> Option.is_none lobby.seats.(seat))
  in
  Playing
    (new_game ~seed ~seats:lobby.seats ~bots ~bot_mode:lobby.bot_mode names)

(** find player from id *)
let seat_of_join_id seats join_id =
  Array.find_index
    (function
      | Some player -> player.join_id = join_id
      | None -> false)
    seats

(** put player in seat *)
let set_seat seats seat player =
  let updated = Array.copy seats in
  updated.(seat) <- player;
  updated

(** http responses *)
let resp code message = Comms.play_resp_son_to_yojson { Comms.code; message }

(** get game state to send to clients for rendering *)
let view game pid =
  Model.get_player_view game.state (Model.get_player_by_id game.state pid)

(** check whose turn it is *)
let current_player game = (view game 0).pi_current_player

(** get list of legal cards so the others appear disabled in view *)
let legal_card_list game pid =
  if game.over || game.round_ends_at <> None then []
  else
    let player = Model.get_player_by_id game.state pid in
    Model.list_of_hand (view game pid).pi_current_cards
    |> List.filter (fun card ->
        try Model.valid_move game.state player card
        with
        | Exceptions.OutOfOrder
        | Exceptions.CardNotHeld
        | Exceptions.IllegalCard
        ->
          false)

(** get state based on player id (ie just their cards etc) *)
let state_for_player (game : game) (pid : int) : Comms.state_son =
  let p = view game pid in
  let round_over = game.round_ends_at <> None || game.over in
  {
    Comms.game_started = true;
    bot_mode = game.bot_mode;
    round_over;
    game_over = game.over;
    trump = Card.string_of_suit p.pi_trump false;
    player_hand =
      List.map Card.string_of_card (Model.list_of_hand p.pi_current_cards);
    table =
      List.init 4 (fun uid ->
          Option.map Card.string_of_card (Model.array_of_table p.pi_table).(uid));
    current_suit =
      Option.map (fun s -> Card.string_of_suit s false) p.pi_current_suit;
    legal_cards = List.map Card.string_of_card (legal_card_list game pid);
    hand_sizes =
      List.init 4 (fun uid ->
          List.length (Model.list_of_hand (view game uid).pi_current_cards));
    names = game.names;
    round_number = p.pi_round_number;
    current_player = p.pi_current_player;
    team_0_score = fst (Model.get_team_scores game.state);
    team_1_score = snd (Model.get_team_scores game.state);
    round_winner =
      (if round_over then Model.get_round_winner game.state else -1);
  }

(** info for rendering lobby *)
let lobby_state (lobby : lobby) : Comms.state_son =
  {
    Comms.game_started = false;
    bot_mode = lobby.bot_mode;
    round_over = false;
    game_over = false;
    trump = "";
    player_hand = [];
    table = [ None; None; None; None ];
    current_suit = None;
    legal_cards = [];
    hand_sizes = [ 0; 0; 0; 0 ];
    names =
      Array.to_list lobby.seats
      |> List.map (function
        | Some player -> player.name
        | None -> "");
    round_number = 0;
    current_player = -1;
    team_0_score = 0;
    team_1_score = 0;
    round_winner = -1;
  }

(* ---------- applying a move ---------- *)

(* Plays an already validated [card]; ends the round after the 4th card. *)
let apply_card game player card =
  let game =
    {
      game with
      state = Model.make_move game.state player card;
      moves_in_round = game.moves_in_round + 1;
    }
  in
  if game.moves_in_round = 4 then
    (* first half of the ending: end_round now, new_round later *)
    let rounds_done = game.rounds_done + 1 in
    let last = rounds_done = 13 in
    {
      game with
      state = Model.end_round game.state;
      moves_in_round = 0;
      rounds_done;
      round_ends_at =
        (if last then None else Some (Unix.gettimeofday () +. round_delay));
      over = last;
    }
  else game

(** try to play player move, barring illegal move *)
let attempt_move game seat card_code : game * Yojson.Safe.t =
  if game.over then (game, resp 403 "Game is over")
  else if game.round_ends_at <> None then
    (game, resp 403 "The round is ending, wait for the next")
  else if List.mem seat game.bots then
    (game, resp 403 "That seat is played by a bot")
  else
    try
      let player = Model.get_player_by_id game.state seat in
      let card = Card.card_of_string card_code in
      if Model.valid_move game.state player card then
        (apply_card game player card, resp 200 "Card played")
      else (game, resp 401 "Not a valid move")
    with
    | Exceptions.OutOfOrder -> (game, resp 403 "It is not your turn")
    | Exceptions.CardNotHeld -> (game, resp 403 "You do not own that card")
    | Exceptions.IllegalCard ->
        (game, resp 403 "You must play a card with the current suit in play")
    | Failure _ | Invalid_argument _ | Exceptions.MalformedCard _ ->
        (game, resp 403 "Your card is malformed")

(* ---------- timers: round ending and lobby timeout ---------- *)

(* Second half of the ending: every bot records the finished trick in its
   memory, then the table is reset for the next round. *)
let finish_round game =
  let table = (view game 0).pi_table in
  {
    game with
    state = Model.new_round game.state;
    round_ends_at = None;
    memories = Array.map (fun m -> Bot.observe m table) game.memories;
  }

(** cleanup after showing final round state for a bit *)
let expire_round game =
  match game.round_ends_at with
  | Some t when Unix.gettimeofday () >= t -> finish_round game
  | _ -> game

(** timeout if not enough people join *)
let expire_lobby ~seed srv =
  match srv with
  | Lobby ({ first_join_at = Some t; _ } as lobby)
    when Unix.gettimeofday () -. t >= lobby_timeout ->
      print_endline
        (Printf.sprintf "Lobby timed out; filling open seats with %s bots."
           (if lobby.bot_mode = 0 then "classic"
            else if lobby.bot_mode = 1 then "smart"
            else "counting"));
      start_game ~seed lobby
  | _ -> srv

(* Applies whichever timer is due. Cheap and synchronous; called on every
   request and by the background ticker, so progress never depends on polls. *)
let tick ~seed srv =
  match srv with
  | Lobby _ -> expire_lobby ~seed srv
  | Playing game -> Playing (expire_round game)

(* ---------- bots ---------- *)

(* A human left mid-game: their seat is played by a classic bot from now on. Ids
   stay fixed, so nobody else's seat number changes. *)
let leave_seat (game : game) pid =
  {
    game with
    seats = set_seat game.seats pid None;
    bots = pid :: game.bots;
    replaced = pid :: game.replaced;
    names =
      List.mapi (fun i n -> if i = pid then "Ghost of " ^ n else n) game.names;
  }

let is_bot_turn game =
  (not game.over) && game.round_ends_at = None
  && List.mem (current_player game) game.bots

(* If it is a bot's turn, asks the seat's bot for a card and plays it based on
   user preference before the game started The call runs in a worker thread, so
   a blocking delay inside the bot never freezes the HTTP server. The game is
   re-read afterwards and the move is dropped if anything changed in the
   meantime. *)
let bot_step (server : server ref) : unit Lwt.t =
  match !server with
  | Playing game when is_bot_turn game -> (
      let pid = current_player game in
      let stamp = (game.rounds_done, game.moves_in_round) in
      let info = view game pid in
      let bot_mode = if List.mem pid game.replaced then 0 else game.bot_mode in
      let choose =
        if bot_mode = 0 then Bot.next_move
        else if bot_mode = 1 then Bot.smart_move
        else Bot.counting_move game.memories.(pid)
      in
      Lwt.catch
        (fun () -> Lwt_preemptive.detach choose info >|= Option.some)
        (fun exn ->
          Lwt_io.eprintlf "Bot %d failed: %s" pid (Printexc.to_string exn)
          >|= fun () -> None)
      >>= fun choice ->
      match !server with
      | Playing g
        when (g.rounds_done, g.moves_in_round) = stamp
             && is_bot_turn g
             && current_player g = pid -> (
          let player = Model.get_player_by_id g.state pid in
          let ok card =
            try Model.valid_move g.state player card
            with
            | Exceptions.OutOfOrder
            | Exceptions.CardNotHeld
            | Exceptions.IllegalCard
            ->
              false
          in
          let card =
            match choice with
            | Some c when ok c -> Some c
            | _ -> (
                (* the bot failed or chose illegally: play any legal card so the
                   game can never stall *)
                match legal_card_list g pid with
                | c :: _ -> Some c
                | [] -> None)
          in
          match card with
          | Some c ->
              server := Playing (apply_card g player c);
              Lwt.return_unit
          | None -> Lwt_io.eprintlf "Bot %d has no legal card" pid)
      | _ -> Lwt.return_unit)
  | _ -> Lwt.return_unit

let rec ticker ~seed (server : server ref) =
  Lwt.catch
    (fun () ->
      server := tick ~seed !server;
      bot_step server)
    (fun exn -> Lwt_io.eprintlf "Ticker error: %s" (Printexc.to_string exn))
  >>= fun () ->
  Lwt_unix.sleep tick_interval >>= fun () -> ticker ~seed server

(* ---------- request handling (transport independent) ---------- *)

let handle_message ~seed (srv : server) (json : Yojson.Safe.t) :
    server * (Yojson.Safe.t, string) result =
  match srv with
  | Lobby lobby as srv -> (
      match Comms.join_son_of_yojson json with
      | Ok { Comms.name } -> (
          match Array.find_index Option.is_none lobby.seats with
          | None -> (srv, Error "lobby is full")
          | Some seat ->
              let name = String.trim name in
              let name = if name = "" then "Guest Player" else name in
              let join_id = lobby.next_join_id in
              let seats = set_seat lobby.seats seat (Some { join_id; name }) in
              let first_join_at =
                match lobby.first_join_at with
                | None -> Some (Unix.gettimeofday ())
                | some -> some
              in
              let lobby =
                { lobby with seats; first_join_at; next_join_id = join_id + 1 }
              in
              let srv =
                if Array.for_all Option.is_some seats then
                  start_game ~seed lobby
                else Lobby lobby
              in
              (srv, Ok (Comms.get_pid_son_to_yojson { your_id = join_id; seat }))
          )
      | Error _ -> (
          match Comms.req_son_of_yojson json with
          | Ok { Comms.player_id }
            when Option.is_some (seat_of_join_id lobby.seats player_id) ->
              (srv, Ok (Comms.state_son_to_yojson (lobby_state lobby)))
          | Ok _ -> (srv, Error "unassigned player id")
          | Error _ -> (
              match Comms.bot_mode_son_of_yojson json with
              | Ok { Comms.me; bot_mode } ->
                  if Option.is_some (seat_of_join_id lobby.seats me) then
                    ( Lobby { lobby with bot_mode },
                      Ok (resp 200 "Bot strategy updated") )
                  else (srv, Ok (resp 401 "Unknown player id"))
              | Error _ -> (
                  match Comms.play_card_son_of_yojson json with
                  | Ok _ -> (srv, Ok (resp 403 "The game has not started"))
                  | Error _ -> (srv, Error "unrecognized request")))))
  | Playing game -> (
      match Comms.play_card_son_of_yojson json with
      | Ok { Comms.me; card } ->
          let game, r =
            match seat_of_join_id game.seats me with
            | Some seat -> attempt_move game seat card
            | None -> (game, resp 401 "Unknown player id")
          in
          (Playing game, Ok r)
      | Error _ -> (
          match Comms.req_son_of_yojson json with
          | Ok { Comms.player_id } -> (
              match seat_of_join_id game.seats player_id with
              | Some seat ->
                  ( Playing game,
                    Ok (Comms.state_son_to_yojson (state_for_player game seat))
                  )
              | None -> (Playing game, Error "unknown player id"))
          | Error _ -> (
              match Comms.bot_mode_son_of_yojson json with
              | Ok _ ->
                  (Playing game, Ok (resp 403 "The game has already started"))
              | Error _ -> (
                  match Comms.join_son_of_yojson json with
                  | Ok _ -> (Playing game, Error "game already started")
                  | Error _ -> (Playing game, Error "unrecognized request")))))

let handle_start ~seed srv join_id =
  match srv with
  | Lobby lobby when Option.is_some (seat_of_join_id lobby.seats join_id) ->
      (start_game ~seed lobby, Ok (resp 200 "Game started"))
  | Playing game when Option.is_some (seat_of_join_id game.seats join_id) ->
      (srv, Ok (resp 200 "Game already started"))
  | _ -> (srv, Ok (resp 401 "Unknown player id"))

let handle_leave srv join_id =
  match srv with
  | Lobby lobby -> (
      match seat_of_join_id lobby.seats join_id with
      | None -> (srv, Ok (resp 200 "Seat already released"))
      | Some seat ->
          let seats = set_seat lobby.seats seat None in
          let first_join_at =
            if Array.for_all Option.is_none seats then None
            else lobby.first_join_at
          in
          ( Lobby { lobby with seats; first_join_at },
            Ok (resp 200 "Seat released") ))
  | Playing game -> (
      match seat_of_join_id game.seats join_id with
      | None -> (srv, Ok (resp 200 "Seat already released"))
      | Some _ when game.over -> (srv, Ok (resp 200 "The game is over"))
      | Some seat ->
          print_endline
            (Printf.sprintf "Seat %d left; a classic bot takes over." seat);
          (Playing (leave_seat game seat), Ok (resp 200 "Seat handed to a bot"))
      )

let handle_json ~seed (srv : server) (json : Yojson.Safe.t) :
    server * (Yojson.Safe.t, string) result =
  let srv = tick ~seed srv in
  match Comms.peek_son_of_yojson json with
  | Ok _ -> (
      match srv with
      | Lobby lobby -> (srv, Ok (Comms.state_son_to_yojson (lobby_state lobby)))
      | Playing _ -> (srv, Error "game already started"))
  | Error _ -> (
      match Comms.leave_son_of_yojson json with
      | Ok { Comms.leaving } -> handle_leave srv leaving
      | Error _ -> (
          match Comms.start_son_of_yojson json with
          | Ok { Comms.starting } -> handle_start ~seed srv starting
          | Error _ -> handle_message ~seed srv json))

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
        Lwt_io.with_file ~mode:Lwt_io.input (static_dir ^ rel) (fun ic ->
            Lwt_io.read ic)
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
  let server =
    ref
      (Lobby
         {
           seats = Array.make num_players None;
           next_join_id = 0;
           first_join_at = None;
           bot_mode = 0;
         })
  in
  Lwt_main.run
    ( Lwt_io.establish_server_with_client_address
        (Unix.ADDR_INET (Unix.inet_addr_any, port))
        (fun _addr (ic, oc) -> handle_connection ~static_dir ~seed server ic oc)
    >>= fun _server ->
      Lwt_io.printlf "Whist server on http://0.0.0.0:%d, waiting for %d players"
        port num_players
      >>= fun () ->
      Lwt.async (fun () -> ticker ~seed server);
      fst (Lwt.wait ()) )
