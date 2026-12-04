(* server.ml *)
open Lwt.Infix

let port = 8080
let num_players = 4

(* ---------- helpers ---------- *)

let read_json ic : (Yojson.Safe.t, string) result Lwt.t =
  Lwt_io.read_line_opt ic >|= function
  | None -> Error "connection closed"
  | Some line ->
    (try Ok (Yojson.Safe.from_string line)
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
  round_finished : bool;  (* end_round done, new_round not yet *)
  over : bool;
}

(* TODO: build a real state_son from the model for this player *)
let state_for_player (game : game) (pid : int) : Comms.state_son =
  let p = Model.get_player_view game.state (Model.get_player_by_id game.state pid) in
  { Comms.trump = Card.string_of_suit p.pi_trump false;
    player_hand = List.map (fun x -> Card.string_of_card x) p.pi_current_cards;
    table = Model.string_list_of_table p.pi_table;
    round_number = p.pi_round_number;
    current_player = p.pi_current_player;
    team_0_score = fst (Model.get_team_scores game.state);
    team_1_score = snd (Model.get_team_scores game.state);
    round_winner = -1;
    game_over = game.over }

(* ---------- phase 1: wait for all players ---------- *)

(* Replies to each player with their id immediately, then closes the
   connection. Returns once num_players valid joins have been handled. *)
let rec collect_players sock n =
  if n = num_players then Lwt.return_unit
  else
    accept_conn sock >>= fun ((ic, oc) as conn) ->
    Lwt.catch
      (fun () ->
        read_json ic >>= function
        | Error msg ->
          Lwt_io.eprintlf "Join rejected: %s" msg >|= fun () -> false
        | Ok json ->
          (match Comms.est_ip_son_of_yojson json with
           | Ok { Comms.my_ip } ->
             send_json oc (Comms.get_pid_son_to_yojson { Comms.your_id = n })
             >>= fun () ->
             Lwt_io.printlf "Player %d joined from %s (%d/%d)"
               n my_ip (n + 1) num_players
             >|= fun () -> true
           | Error msg ->
             Lwt_io.eprintlf "Join rejected (bad init message): %s" msg
             >|= fun () -> false))
      (fun exn ->
        Lwt_io.eprintlf "Join failed: %s" (Printexc.to_string exn)
        >|= fun () -> false)
    >>= fun joined ->
    close_conn conn >>= fun () ->
    collect_players sock (if joined then n + 1 else n)

(* ---------- phase 2: applying a move ---------- *)

let attempt_move game (m : Comms.play_card_son) : game * Comms.play_resp_son =
  if game.over then (game, {Comms.code = 403; message = "Game is over"})
  else
    try
      (* Start the next trick lazily, so clients can still poll the
         finished trick (and round_winner) after the 4th card. *)
      let game =
        if game.round_finished then
          { game with state = Model.new_round game.state;
                      round_finished = false }
        else game
      in
      let player = Model.get_player_by_id game.state m.Comms.me in
      let card = Card.card_of_string m.Comms.card in
      if Model.valid_move game.state player card then begin
        let game =
          { game with state = Model.make_move game.state player card;
                      moves_in_round = game.moves_in_round + 1 }
        in
        let game =
          if game.moves_in_round = 4 then
            let rounds_done = game.rounds_done + 1 in
            { state = Model.end_round game.state;
              moves_in_round = 0;
              rounds_done;
              round_finished = (rounds_done < 13);
              over = (rounds_done = 13) }
          else game
        in
        (game, {Comms.code = 200; message = "Card played"})
      end
      else (game, {Comms.code = 401; message = "Not a valid move"})
    with
    | Exceptions.OutOfOrder -> (game, {Comms.code = 403; message = "It is not your turn"})
    | Exceptions.CardNotHeld -> (game, {Comms.code = 403; message = "You do not own that card"})
    | Exceptions.IllegalCard ->
        (game, {Comms.code = 403; message = "You must play a card with the current suit in play"})
    | Failure msg | Invalid_argument msg ->
        (game, {Comms.code = 403; message = "Your card is malformed"})

(* ---------- phase 2: request handling ---------- *)

(* Returns the (possibly updated) game. *)
let handle_request game (ic, oc) : game Lwt.t =
  read_json ic >>= function
  | Error msg -> Lwt_io.eprintlf "Bad request: %s" msg >|= fun () -> game
  | Ok json ->
    (* make_move_son must be tried first: it also contains player_id,
       so it would otherwise parse as a req_son and the card be ignored. *)
    (match Comms.play_card_son_of_yojson json with
     | Ok m ->
       let game, resp =
         if valid_pid m.Comms.me then attempt_move game m
         else (game, {Comms.code = 401; message = "Unknown player id"})
       in
       send_json oc (Comms.play_resp_son_to_yojson resp) >|= fun () -> game
     | Error _ ->
       (match Comms.req_son_of_yojson json with
        | Ok { Comms.player_id } when valid_pid player_id ->
          send_json oc
            (Comms.state_son_to_yojson (state_for_player game player_id))
          >|= fun () -> game
        | Ok { Comms.player_id } ->
          Lwt_io.eprintlf "Unknown player id %d" player_id >|= fun () -> game
        | Error msg ->
          Lwt_io.eprintlf "Bad request shape: %s" msg >|= fun () -> game))

let rec serve game sock =
  accept_conn sock >>= fun conn ->
  Lwt.catch
    (fun () -> handle_request game conn)
    (fun exn ->
      Lwt_io.eprintlf "Request failed: %s" (Printexc.to_string exn)
      >|= fun () -> game)
  >>= fun game ->
  close_conn conn >>= fun () ->
  serve game sock

(* ---------- main ---------- *)

let run seed =
  let rng = Random.State.make [| seed |] in
  let game = { state = Model.init rng; moves_in_round = 0;
               rounds_done = 0; round_finished = false; over = false } in
  let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  Lwt_main.run (
    Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_any, port)) >>= fun () ->
    Lwt_unix.listen sock 16;
    Lwt_io.printlf "Waiting for %d players on port %d..." num_players port >>= fun () ->
    collect_players sock 0 >>= fun () ->
    Lwt_io.printl "All players joined, game starting." >>= fun () ->
    serve game sock)