let clear_screen () =
  print_string "\027[2J\027[H";
  flush stdout

let print_end_round (state : Comms.state_son) =
  let player_id = state.round_winner in
  Printf.printf "Round over. +1 trick for Team %d\n" (2 - (player_id mod 2));
  Printf.printf "Winning player: %d\n" player_id;
  (* converts 1,3 -> 1, 2,4 -> 2 *)
  flush stdout

let string_of_table (table : string list) viewer_id =
  table
  |> List.mapi (fun id card ->
      let player_label =
        if id = viewer_id then "You" else Printf.sprintf "Player %d" (id + 1)
      in
      Printf.sprintf "%s [%s]" player_label card)
  |> String.concat "  "

let string_of_hand hand =
  List.fold_left (fun acc card -> acc ^ card ^ " ") "" hand
let print_game_state (state : Comms.state_son) player_id =
  clear_screen ();
  (* let info = Model.get_player_view state player in *)
  let team_zero, team_one = state.team_0_score, state.team_1_score in
  let your_score, their_score =
    if player_id mod 2 = 0 then (team_zero, team_one) else (team_one, team_zero)
  in
  Printf.printf "\n";
  let table = string_of_table state.table player_id in
  let hand = string_of_hand state.player_hand in
  Printf.printf "Trick %d of 13 | Trump Suit: %s\n" (state.round_number + 1)
    state.trump;
  Printf.printf "Score:  (You) Team 0: %d, (Opponents) Team 1: %d\n" your_score
    their_score;
  Printf.printf "Table: %s\nYour hand: %s\n" table
    (if hand = "" then "(empty)" else hand);
  flush stdout

let print_final (state : Comms.state_son) player_id (*state player*) =
  clear_screen ();
  (* let info = Model.get_player_view state player in *)
  let team_zero, team_one = state.team_0_score, state.team_1_score in
  let your_score, their_score =
    if player_id mod 2 = 0 then (team_zero, team_one) else (team_one, team_zero)
  in
  let result =
    if your_score > their_score then "Your team won!" else "Your team lost."
  in
  Printf.printf "Game over. %s\nFinal score: your team %d, opponents %d\n"
    result your_score their_score;
  flush stdout


let print_error error = print_endline error