(* server.ml *)
open Lwt.Infix

let port = 8080
let num_players = 4
let round_delay = 3.0 (* seconds the finished round stays on screen *)

(* ---------- helpers ---------- *)

let read_json ic : (Yojson.Safe.t, string) result Lwt.t =
  Lwt_io.read_line_opt ic >|= function
  | None -> Error "connection closed"
  | Some line -> (
      try Ok (Yojson.Safe.from_string line)
      with Yojson.Json_error msg -> Error ("bad json: " ^ msg))

let send_json oc json =
  Lwt_io.write_line oc (Yojson.Safe.to_string json) >>= fun () ->
  Lwt_io.flush oc

let ignore_exn f = Lwt.catch f (fun _ -> Lwt.return_unit)

let close_conn (ic, oc) =
  ignore_exn (fun () -> Lwt_io.close oc) >>= fun () ->
  ignore_exn (fun () -> Lwt_io.close ic)

let accept_conn sock =
  Lwt_unix.accept sock >|= fun (fd, _addr) ->
  (Lwt_io.of_fd ~mode:Lwt_io.input fd, Lwt_io.of_fd ~mode:Lwt_io.output fd)

let valid_pid pid = pid >= 0 && pid < num_players

(* ---------- game state ---------- *)

type game = {
  state : Model.state;
  moves_in_round : int;
  rounds_done : int;
  round_ends_at : float option;
      (* Some t: end_round done, new_round due at time t *)
  over : bool;
}

let state_for_player (game : game) (pid : int) : Comms.state_son =
  let p =
    Model.get_player_view game.state (Model.get_player_by_id game.state pid)
  in
  {
    Comms.trump = Card.string_of_suit p.pi_trump false;
    game_started = true;
    round_over = game.round_ends_at <> None || game.over;
    player_hand = List.map (fun x -> Card.string_of_card x) p.pi_current_cards;
    table = Model.string_list_of_table p.pi_table;
    round_number = p.pi_round_number;
    current_player = p.pi_current_player;
    team_0_score = fst (Model.get_team_scores game.state);
    team_1_score = snd (Model.get_team_scores game.state);
    round_winner = Model.get_round_winner game.state;
    game_over = game.over;
  }

let lobby_state : Comms.state_son =
  {
    Comms.game_started = false;
    round_over = false;
    trump = "";
    player_hand = [];
    table = [];
    round_number = 0;
    current_player = -1;
    team_0_score = 0;
    team_1_score = 0;
    round_winner = -1;
    game_over = false;
  }

(* ---------- phase 1: wait for all players ---------- *)

(* Replies to each player with their id immediately, then closes the
   connection. Polls from already-joined players get a lobby state. Returns
   once num_players valid joins have been handled. *)
let rec collect_players sock n =
  if n = num_players then Lwt.return_unit
  else
    accept_conn sock >>= fun ((ic, oc) as conn) ->
    Lwt.catch
      (fun () ->
        read_json ic >>= function
        | Error msg ->
            Lwt_io.eprintlf "Lobby: bad request: %s" msg >|= fun () -> false
        | Ok json -> (
            match Comms.est_ip_son_of_yojson json with
            | Ok { Comms.my_ip } ->
                send_json oc
                  (Comms.get_pid_son_to_yojson { Comms.your_id = n })
                >>= fun () ->
                Lwt_io.printlf "Player %d joined from %s (%d/%d)" n my_ip
                  (n + 1) num_players
                >|= fun () -> true
            | Error _ -> (
                match Comms.req_son_of_yojson json with
                | Ok { Comms.player_id } when player_id >= 0 && player_id < n ->
                    send_json oc (Comms.state_son_to_yojson lobby_state)
                    >|= fun () -> false
                | Ok { Comms.player_id } ->
                    Lwt_io.eprintlf
                      "Lobby: rejected poll from unassigned player id %d \
                       (assigned so far: %d)"
                      player_id n
                    >|= fun () -> false
                | Error msg ->
                    Lwt_io.eprintlf "Lobby: unrecognized request: %s | got: %s"
                      msg
                      (Yojson.Safe.to_string json)
                    >|= fun () -> false)))
      (fun exn ->
        Lwt_io.eprintlf "Lobby request failed: %s" (Printexc.to_string exn)
        >|= fun () -> false)
    >>= fun joined ->
    close_conn conn >>= fun () ->
    collect_players sock (if joined then n + 1 else n)

(* ---------- phase 2: applying a move ---------- *)

let attempt_move game (m : Comms.play_card_son) : game * Comms.play_resp_son =
  if game.over then (game, { Comms.code = 403; message = "Game is over" })
  else if game.round_ends_at <> None then
    ( game,
      { Comms.code = 403; message = "The round is ending, wait for the next" }
    )
  else
    try
      let player = Model.get_player_by_id game.state m.Comms.me in
      let card = Card.card_of_string m.Comms.card in
      if Model.valid_move game.state player card then begin
        let game =
          {
            game with
            state = Model.make_move game.state player card;
            moves_in_round = game.moves_in_round + 1;
          }
        in
        let game =
          if game.moves_in_round = 4 then
            (* first half of the ending: end_round now, new_round later *)
            let rounds_done = game.rounds_done + 1 in
            let last = rounds_done = 13 in
            {
              state = Model.end_round game.state;
              moves_in_round = 0;
              rounds_done;
              round_ends_at =
                (if last then None
                 else Some (Unix.gettimeofday () +. round_delay));
              over = last;
            }
          else game
        in
        (game, { Comms.code = 200; message = "Card played" })
      end
      else (game, { Comms.code = 401; message = "Not a valid move" })
    with
    | Exceptions.OutOfOrder ->
        (game, { Comms.code = 403; message = "It is not your turn" })
    | Exceptions.CardNotHeld ->
        (game, { Comms.code = 403; message = "You do not own that card" })
    | Exceptions.IllegalCard ->
        ( game,
          {
            Comms.code = 403;
            message = "You must play a card with the current suit in play";
          } )
    | Exceptions.MalformedCard s ->
        (game, { Comms.code = 403; message = "Your card is malformed: " ^ s })
    | Failure _ | Invalid_argument _ ->
        (game, { Comms.code = 403; message = "Your card is malformed" })

(* Second half of the ending: reset the table for the next round. *)
let finish_round game =
  { game with state = Model.new_round game.state; round_ends_at = None }

(* Applies new_round if the finished round's display time is up. *)
let expire_round game =
  match game.round_ends_at with
  | Some t when Unix.gettimeofday () >= t -> finish_round game
  | _ -> game

(* ---------- phase 2: request handling ---------- *)

(* Returns the (possibly updated) game. *)
let handle_request game (ic, oc) : game Lwt.t =
  read_json ic >>= function
  | Error msg -> Lwt_io.eprintlf "Bad request: %s" msg >|= fun () -> game
  | Ok json -> (
      (* play_card_son must be tried first: it is checked before req_son so a
         move is never mistaken for a state poll. *)
      match Comms.play_card_son_of_yojson json with
      | Ok m ->
          let game, resp =
            if valid_pid m.Comms.me then attempt_move game m
            else (game, { Comms.code = 401; message = "Unknown player id" })
          in
          send_json oc (Comms.play_resp_son_to_yojson resp) >|= fun () -> game
      | Error _ -> (
          match Comms.req_son_of_yojson json with
          | Ok { Comms.player_id } when valid_pid player_id ->
              send_json oc
                (Comms.state_son_to_yojson (state_for_player game player_id))
              >|= fun () -> game
          | Ok { Comms.player_id } ->
              Lwt_io.eprintlf "Unknown player id %d" player_id >|= fun () ->
              game
          | Error msg ->
              Lwt_io.eprintlf "Bad request shape: %s" msg >|= fun () -> game))

let rec serve game sock =
  accept_conn sock >>= fun conn ->
  let game = expire_round game in
  Lwt.catch
    (fun () -> handle_request game conn)
    (fun exn ->
      Lwt_io.eprintlf "Request failed: %s" (Printexc.to_string exn)
      >|= fun () -> game)
  >>= fun game ->
  close_conn conn >>= fun () -> serve game sock

(* ---------- main ---------- *)

let run seed =
  let rng = Random.State.make [| seed |] in
  let game =
    {
      state = Model.init rng;
      moves_in_round = 0;
      rounds_done = 0;
      round_ends_at = None;
      over = false;
    }
  in
  let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  Lwt_main.run
    ( Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_any, port))
    >>= fun () ->
      Lwt_unix.listen sock 16;
      Lwt_io.printlf "Waiting for %d players on port %d..." num_players port
      >>= fun () ->
      collect_players sock 0 >>= fun () ->
      Lwt_io.printl "All players joined, game starting." >>= fun () ->
      serve game sock )