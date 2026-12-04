open Js_of_ocaml_lwt
open Lwt.Syntax
open Whist
open App_state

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

let return_to_lobby () =
  state.gen <- state.gen + 1;
  state.phase <- Lobby;
  state.model <- None;
  state.last_trick <- None;
  state.last_trick_open <- false;
  state.error_banner <- None;
  render ()

let play_human_card (card : Card.card) =
  match (state.phase, state.model) with
  | Playing, Some st -> (
      let p0 = Model.get_player_by_id st 0 in
      try
        if Model.valid_move st p0 card then begin
          let next_st = Model.make_move st p0 card in
          state.model <- Some next_st;
          state.error_banner <- None;
          let gen = state.gen in
          Lwt.async (fun () -> advance_after_play ~gen)
        end
      with
      | Exceptions.OutOfOrder ->
          state.error_banner <- Some "It is not your turn right now.";
          render ()
      | Exceptions.CardNotHeld ->
          state.error_banner <- Some "You do not hold that card.";
          render ()
      | Exceptions.IllegalCard ->
          state.error_banner <-
            Some "You must follow the round suit while you hold it.";
          render ())
  | _ -> ()
