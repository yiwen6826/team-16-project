open Js_of_ocaml_lwt
open Lwt.Syntax
open App_state
open Whist

let poll_interval = 0.5

(* The server reports the 4th card and "round over" in one message. This is how
   long the four laid cards stay on the table before they are collected. *)
let reveal_delay = 1.0

(** [record_round snap] runs once when a round finishes: it credits the winner
    and remembers the plays for the "last round" modal. *)
let record_round (snap : Comms.state_son) =
  let winner_uid = snap.round_winner in
  if winner_uid >= 0 && winner_uid < 4 then begin
    state.tricks_won.(winner_uid) <- state.tricks_won.(winner_uid) + 1;
    let plays =
      List.init 4 (fun uid ->
          match table_at snap uid with
          | Some card -> Some (uid, card)
          | None -> None)
      |> List.filter_map Fun.id
    in
    (* Model.end_round leaves current_suit set, so the snapshot itself has the
       round suit; last_round_suit is only a fallback. *)
    let round_suit =
      match (snap.current_suit, state.last_round_suit) with
      | Some s, _ -> suit_of_comms s
      | None, Some s -> s
      | None, None -> suit_of_comms snap.trump
    in
    state.last_trick <-
      Some
        {
          trick_number = Array.fold_left ( + ) 0 state.tricks_won;
          round_suit;
          winner_uid;
          winning_team = winner_uid mod 2;
          plays;
        }
  end

let status_for (snap : Comms.state_son) =
  if snap.game_over then
    let t0, t1 = (snap.team_0_score, snap.team_1_score) in
    let winning_team = if t0 > t1 then 0 else 1 in
    Printf.sprintf "%s wins the 13-round game (%d–%d)"
      (team_name winning_team) (max t0 t1) (min t0 t1)
  else if snap.round_over then
    Printf.sprintf "%s (%s) wins the round"
      (seat_display_name snap.round_winner)
      (team_name (snap.round_winner mod 2))
  else current_round_turn_status snap

(** [apply_snapshot snap] folds a new server snapshot into [state]. *)
let apply_snapshot (snap : Comms.state_son) =
  let was_round_over =
    match state.snapshot with
    | Some p -> p.round_over
    | None -> false
  in
  state.names <- snap.names;
  if not snap.game_started then state.phase <- Lobby
  else begin
    (match snap.current_suit with
    | Some s when not snap.round_over ->
        state.last_round_suit <- Some (suit_of_comms s)
    | _ -> ());
    let target =
      if snap.game_over then Game_complete
      else if snap.round_over then Trick_complete snap.round_winner
      else Playing
    in
    if snap.round_over && not was_round_over then begin
      record_round snap;
      (* Show the finished round with all four cards laid (the table view
         ignores turns while round_over is set), then switch to the collect
         view. Without this the 4th card is swept away the moment it lands. *)
      state.phase <- Playing;
      let gen = state.gen in
      Lwt.async (fun () ->
          let* () = Lwt_js.sleep reveal_delay in
          (match state.snapshot with
          | Some s when state.gen = gen && s.round_over && state.phase = Playing
            ->
              state.phase <- target;
              state.status_message <- status_for s;
              render ()
          | _ -> ());
          Lwt.return_unit)
    end
    else begin
      state.phase <- target;
      state.status_message <- status_for snap
    end
  end;
  state.snapshot <- Some snap

(** [refresh_once ~gen] fetches the state once and re-renders only if
    something changed, so polling does not wipe focus or flicker. *)
let refresh_once ~gen =
  let* res = Net.fetch_state state.join_id in
  if state.gen <> gen then Lwt.return_unit
  else begin
    (match res with
    | Ok snap ->
        if state.disconnected || state.snapshot <> Some snap then begin
          state.disconnected <- false;
          apply_snapshot snap;
          render ()
        end
    | Error msg ->
        if not state.disconnected then begin
          state.disconnected <- true;
          state.error_banner <- Some ("Connection problem: " ^ msg);
          render ()
        end);
    Lwt.return_unit
  end

let rec poll ~gen =
  if state.gen <> gen then Lwt.return_unit
  else
    let* () = Lwt_js.sleep poll_interval in
    let* () = refresh_once ~gen in
    poll ~gen

let lobby_watch_interval = 1.0

(** Before the player has a seat there is no id to poll with, so this asks the
    server for a read-only view of the lobby (who has joined so far). It stops
    once the player joins, the generation changes, or the server says the game
    has already started. *)
let rec watch_lobby ~gen =
  if state.gen <> gen || state.joined then Lwt.return_unit
  else
    let* res = Net.fetch_lobby () in
    if state.gen <> gen || state.joined then Lwt.return_unit
    else
      match res with
      | Ok snap ->
          if state.disconnected || state.snapshot <> Some snap then begin
            if state.disconnected then state.error_banner <- None;
            state.disconnected <- false;
            apply_snapshot snap;
            render ()
          end;
          let* () = Lwt_js.sleep lobby_watch_interval in
          watch_lobby ~gen
      | Error "game already started" ->
          state.error_banner <-
            Some "A game is already in progress, so no seats are open.";
          render ();
          Lwt.return_unit
      | Error msg ->
          if not state.disconnected then begin
            state.disconnected <- true;
            state.error_banner <- Some ("Connection problem: " ^ msg);
            render ()
          end;
          let* () = Lwt_js.sleep (2.0 *. lobby_watch_interval) in
          watch_lobby ~gen

let start_lobby_watch () = Lwt.async (fun () -> watch_lobby ~gen:state.gen)

let join () =
  if not state.joined && not state.seat_request_pending then begin
    let name = String.trim state.player_name in
    state.seat_request_pending <- true;
    state.error_banner <- None;
    render ();
    Lwt.async (fun () ->
        let* res = Net.fetch_pid name in
        state.seat_request_pending <- false;
        match res with
        | Ok { Comms.your_id; seat } ->
            state.gen <- state.gen + 1;
            let gen = state.gen in
            state.my_pid <- seat;
            state.join_id <- your_id;
            state.joined <- true;
            state.disconnected <- false;
            state.snapshot <- None;
            state.tricks_won <- [| 0; 0; 0; 0 |];
            state.last_trick <- None;
            state.last_round_suit <- None;
            let* () = refresh_once ~gen in
            poll ~gen
        | Error msg ->
            state.error_banner <- Some ("Could not join: " ^ msg);
            render ();
            Lwt.return_unit)
  end

let request_seat_change request ~failure on_success =
  if state.joined && not state.seat_request_pending then begin
    state.seat_request_pending <- true;
    state.error_banner <- None;
    let join_id = state.join_id in
    render ();
    Lwt.async (fun () ->
        let* response = request join_id in
        state.seat_request_pending <- false;
        (match response with
        | Ok { Comms.code = 200; _ } -> on_success ()
        | Ok { Comms.message; _ } | Error message ->
            state.error_banner <- Some (failure ^ ": " ^ message);
            render ());
        Lwt.return_unit)
  end

let start_game_now () =
  if state.phase = Lobby then
    request_seat_change Net.start_game ~failure:"Could not start the game" render

let show_unseated_lobby () =
  state.gen <- state.gen + 1;
  state.phase <- Lobby;
  state.snapshot <- None;
  state.joined <- false;
  state.disconnected <- false;
  state.names <- [];
  state.last_trick <- None;
  state.last_trick_open <- false;
  state.error_banner <- None;
  render ();
  start_lobby_watch ()

let return_to_lobby () =
  request_seat_change Net.leave ~failure:"Could not leave the game"
    show_unseated_lobby

let play_human_card (card : Card.card) =
  match (state.phase, state.snapshot) with
  | Playing, Some (snap : Comms.state_son) when not snap.Comms.round_over ->
      let gen = state.gen in
      Lwt.async (fun () ->
          let* res = Net.send_move state.join_id (Card.string_of_card card) in
          if state.gen <> gen then Lwt.return_unit
          else
            match res with
            | Ok { Comms.code = 200; _ } ->
                state.error_banner <- None;
                refresh_once ~gen
            | Ok { Comms.message; _ } ->
                state.error_banner <- Some message;
                render ();
                Lwt.return_unit
            | Error msg ->
                state.error_banner <- Some ("Could not send move: " ^ msg);
                render ();
                Lwt.return_unit)
  | _ -> ()

(** [set_smart_bots smart] asks the server to use smart ([true]) or classic
    ([false]) bots. Only works in the lobby, once seated. *)
let set_smart_bots (smart : bool) =
  if state.joined && not state.seat_request_pending then begin
    let gen = state.gen in
    Lwt.async (fun () ->
        let* res = Net.set_bot_mode state.join_id smart in
        if state.gen <> gen then Lwt.return_unit
        else
          match res with
          | Ok { Comms.code = 200; _ } -> refresh_once ~gen
          | Ok { Comms.message; _ } ->
              state.error_banner <- Some message;
              render ();
              Lwt.return_unit
          | Error msg ->
              state.error_banner <-
                Some ("Could not change bot strategy: " ^ msg);
              render ();
              Lwt.return_unit)
  end

(* NEW DEAL / PLAY AGAIN (disabled): the server would need a restart message.
   BOTS (disabled): the old local game below ran the whole game in the
   browser, including [advance_after_play], [run_bot_turns] and
   [start_new_deal]. Kept for reference.


let rec advance_after_play ~gen =
  if state.gen <> gen then Lwt.return_unit
  else
    match state.model with
    | None -> Lwt.return_unit
    | Some st ->
        let p0 = Model.get_player_by_id st 0 in
        let info = Model.get_player_view st p0 in
        if count_table_cards info.pi_table = 4 then begin
          let st_scored = Model.end_round st in
          let winner_uid = Model.get_round_winner st_scored in
          let winning_team = winner_uid mod 2 in
          let round_suit =
            match info.pi_current_suit with
            | Some s -> s
            | None -> info.pi_trump
          in
          let plays =
            List.init 4 (fun uid ->
                match info.pi_table.(uid) with
                | Some card -> Some (uid, card)
                | None -> None)
            |> List.filter_map Fun.id
          in
          state.tricks_won.(winner_uid) <- state.tricks_won.(winner_uid) + 1;
          state.last_trick <-
            Some
              {
                trick_number = info.pi_round_number + 1;
                round_suit;
                winner_uid;
                winning_team;
                plays;
              };
          state.model <- Some st_scored;
          state.phase <- Trick_complete winner_uid;
          state.status_message <-
            Printf.sprintf "%s (%s) wins Round %d"
              (seat_display_name winner_uid)
              (team_name winning_team) (info.pi_round_number + 1);
          render ();
          let* () = Lwt_js.sleep 1.15 in
          if state.gen <> gen then Lwt.return_unit
          else
            let st_next = Model.new_round st_scored in
            let next_info =
              Model.get_player_view st_next (Model.get_player_by_id st_next 0)
            in
            state.model <- Some st_next;
            if next_info.pi_round_number >= 13 then begin
              let t0, t1 = Model.get_team_scores st_next in
              let winning_team = if t0 > t1 then 0 else 1 in
              state.phase <- Game_complete;
              state.status_message <-
                Printf.sprintf "%s wins the 13-round game (%d–%d)"
                  (team_name winning_team) (max t0 t1) (min t0 t1);
              render ();
              Lwt.return_unit
            end
            else begin
              state.phase <- Playing;
              state.status_message <- current_round_turn_status st_next;
              render ();
              run_bot_turns ~gen
            end
        end
        else begin
          state.phase <- Playing;
          state.status_message <- current_round_turn_status st;
          render ();
          run_bot_turns ~gen
        end

and run_bot_turns ~gen =
  if state.gen <> gen || state.phase <> Playing then Lwt.return_unit
  else
    match state.model with
    | None -> Lwt.return_unit
    | Some st -> (
        let curr_player = Model.get_current_player st in
        let curr_uid = Model.get_user_id curr_player in
        if curr_uid = 0 then Lwt.return_unit
        else
          let* () = Lwt_js.sleep 0.58 in
          if state.gen <> gen || state.phase <> Playing then Lwt.return_unit
          else
            match state.model with
            | None -> Lwt.return_unit
            | Some latest ->
                let player = Model.get_current_player latest in
                if Model.get_user_id player = 0 then Lwt.return_unit
                else
                  let info = Model.get_player_view latest player in
                  let chosen = choose_bot_card info in
                  let next_st = Model.make_move latest player chosen in
                  state.model <- Some next_st;
                  advance_after_play ~gen)

let start_new_deal ?(from_lobby = false) () =
  let parsed_seed =
    let trimmed = String.trim state.seed_text in
    if trimmed = "" then Ok (Random.int 999999 + 1)
    else
      match int_of_string_opt trimmed with
      | Some n -> Ok n
      | None ->
          Error "Please enter a valid integer seed, or leave blank for random."
  in
  match parsed_seed with
  | Error msg when from_lobby ->
      state.error_banner <- Some msg;
      render ()
  | Error _ | Ok _ ->
      let seed =
        match parsed_seed with
        | Ok n -> if from_lobby then n else Random.int 999999 + 1
        | Error _ -> Random.int 999999 + 1
      in
      state.gen <- state.gen + 1;
      let rng = Random.State.make [| seed |] in
      let st = Model.init rng in
      state.model <- Some st;
      state.active_seed <- seed;
      state.tricks_won <- [| 0; 0; 0; 0 |];
      state.last_trick <- None;
      state.last_trick_open <- false;
      state.error_banner <- None;
      state.phase <- Playing;
      state.status_message <- current_round_turn_status st;
      render ()

*)
