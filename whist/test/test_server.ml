open OUnit2
open Whist
module Server = Server_lib.Server

(* ---------- helpers ---------- *)

let fresh () =
  Server.Lobby
    {
      seats = Array.make 4 None;
      next_join_id = 0;
      first_join_at = None;
      bot_mode = 0;
    }

let send srv msg = Server.handle_json ~seed:7 srv msg

let ok = function
  | srv, Ok json -> (srv, json)
  | _, Error msg -> assert_failure ("unexpected error: " ^ msg)

let decode of_yojson json =
  match of_yojson json with
  | Ok v -> v
  | Error e -> assert_failure ("cannot decode reply: " ^ e)

let join_msg name = Comms.join_son_to_yojson { Comms.name }
let state_msg player_id = Comms.req_son_to_yojson { Comms.player_id }
let peek_msg = Comms.peek_son_to_yojson { Comms.peek = true }
let start_msg starting = Comms.start_son_to_yojson { Comms.starting }
let leave_msg leaving = Comms.leave_son_to_yojson { Comms.leaving }

let mode_msg me bot_mode =
  Comms.bot_mode_son_to_yojson { Comms.me; bot_mode }

let play_msg me card = Comms.play_card_son_to_yojson { Comms.me; card }

let join name srv =
  let srv, json = ok (send srv (join_msg name)) in
  (srv, decode Comms.get_pid_son_of_yojson json)

let state srv id : Comms.state_son =
  decode Comms.state_son_of_yojson (snd (ok (send srv (state_msg id))))

let peek srv : Comms.state_son =
  decode Comms.state_son_of_yojson (snd (ok (send srv peek_msg)))

(* Sends a message whose reply is a status code and a message. *)
let command srv msg =
  let srv, json = ok (send srv msg) in
  (srv, decode Comms.play_resp_son_of_yojson json)

let expect_code code srv msg =
  let srv, (r : Comms.play_resp_son) = command srv msg in
  assert_equal ~printer:string_of_int ~msg:r.message code r.code;
  srv

let expect_error expected srv msg =
  match send srv msg with
  | _, Error actual -> assert_equal ~printer:Fun.id expected actual
  | _, Ok _ -> assert_failure ("expected error: " ^ expected)

(* Four humans; join ids equal seat numbers. *)
let full_game () =
  List.fold_left
    (fun srv name -> fst (join name srv))
    (fresh ()) [ "A"; "B"; "C"; "D" ]

let turn srv = (state srv 0).current_player

let play_one srv =
  let id = turn srv in
  let card = List.hd (state srv id).legal_cards in
  expect_code 200 srv (play_msg id card)

let play_trick srv = play_one (play_one (play_one (play_one srv)))
let cards = String.concat " "

(* ---------- lobby ---------- *)

let lobby_tests =
  [
    ( "join assigns seats and trims names" >:: fun _ ->
      let srv, a = join "  Ada " (fresh ()) in
      let srv, b = join "   " srv in
      assert_equal (0, 0) (a.your_id, a.seat);
      assert_equal (1, 1) (b.your_id, b.seat);
      assert_equal [ "Ada"; "Guest Player"; ""; "" ] (peek srv).names );
    ( "fourth join starts the game" >:: fun _ ->
      let s = state (full_game ()) 0 in
      assert_bool "started" s.game_started;
      assert_equal [ "A"; "B"; "C"; "D" ] s.names );
    ( "cannot join a started game" >:: fun _ ->
      expect_error "game already started" (full_game ()) (join_msg "E") );
    ( "state requires a seated id" >:: fun _ ->
      expect_error "unassigned player id" (fresh ()) (state_msg 9);
      expect_error "unknown player id" (full_game ()) (state_msg 9) );
    ( "unknown message is rejected" >:: fun _ ->
      expect_error "unrecognized request" (fresh ()) (`Assoc []) );
    ( "only seated players change the bot mode" >:: fun _ ->
      let srv, _ = join "A" (fresh ()) in
      let srv = expect_code 401 srv (mode_msg 9 2) in
      assert_equal 0 (peek srv).bot_mode;
      let srv = expect_code 200 srv (mode_msg 0 2) in
      assert_equal 2 (peek srv).bot_mode );
    ( "cannot play before the game starts" >:: fun _ ->
      ignore (expect_code 403 (fresh ()) (play_msg 0 "x")) );
    ( "start fills empty seats with bots" >:: fun _ ->
      let srv, _ = join "A" (fresh ()) in
      let srv = expect_code 200 srv (start_msg 0) in
      let s = state srv 0 in
      assert_bool "started" s.game_started;
      assert_bool "all named" (List.for_all (( <> ) "") s.names);
      ignore (expect_code 200 srv (start_msg 0)) );
    ( "start rejects an unknown id" >:: fun _ ->
      ignore (expect_code 401 (fresh ()) (start_msg 0)) );
    ( "leaving frees the seat without reusing the id" >:: fun _ ->
      let srv, _ = join "A" (fresh ()) in
      let srv = expect_code 200 srv (leave_msg 0) in
      let srv = expect_code 200 srv (leave_msg 0) in
      let _, b = join "B" srv in
      assert_equal (1, 0) (b.your_id, b.seat) );
    ( "lobby times out into a game" >:: fun _ ->
      match fst (join "A" (fresh ())) with
      | Server.Playing _ -> assert_failure "expected a lobby"
      | Server.Lobby l ->
          (* pretend the first player joined long ago *)
          let srv = Server.Lobby { l with first_join_at = Some 0.0 } in
          assert_bool "started" (state srv 0).game_started );
    ( "timeout clock resets when the lobby empties" >:: fun _ ->
      let srv, _ = join "A" (fresh ()) in
      match expect_code 200 srv (leave_msg 0) with
      | Server.Lobby l -> assert_equal None l.first_join_at
      | Server.Playing _ -> assert_failure "expected a lobby" );
  ]

(* ---------- game ---------- *)

let game_tests =
  [
    ( "opening state" >:: fun _ ->
      let s = state (full_game ()) 0 in
      assert_equal 13 (List.length s.player_hand);
      assert_equal [ 13; 13; 13; 13 ] s.hand_sizes;
      assert_equal [ None; None; None; None ] s.table;
      assert_equal (-1) s.round_winner );
    ( "a legal move updates hand, table and turn" >:: fun _ ->
      let srv = full_game () in
      let id = turn srv in
      let srv = play_one srv in
      let s = state srv id in
      assert_equal 12 (List.length s.player_hand);
      assert_bool "on table" (List.nth s.table id <> None);
      assert_bool "turn passed" (s.current_player <> id) );
    ( "playing out of turn changes nothing" >:: fun _ ->
      let srv = full_game () in
      let id = (turn srv + 1) mod 4 in
      let before = (state srv id).player_hand in
      let srv = expect_code 403 srv (play_msg id (List.hd before)) in
      assert_equal ~printer:cards before (state srv id).player_hand );
    ( "cannot play another player's card" >:: fun _ ->
      let srv = full_game () in
      let id = turn srv in
      let other = List.hd (state srv ((id + 1) mod 4)).player_hand in
      ignore (expect_code 403 srv (play_msg id other)) );
    ( "malformed card is rejected" >:: fun _ ->
      let srv = full_game () in
      ignore (expect_code 403 srv (play_msg (turn srv) "")) );
    ( "unknown player cannot play" >:: fun _ ->
      ignore (expect_code 401 (full_game ()) (play_msg 9 "x")) );
    ( "bot mode is locked once started" >:: fun _ ->
      ignore (expect_code 403 (full_game ()) (mode_msg 0 1)) );
    ( "fourth card ends the round and blocks play" >:: fun _ ->
      let srv = play_trick (full_game ()) in
      let s = state srv 0 in
      assert_bool "round over" s.round_over;
      assert_bool "not game over" (not s.game_over);
      assert_bool "winner" (s.round_winner >= 0 && s.round_winner < 4);
      assert_equal 1 (s.team_0_score + s.team_1_score);
      assert_equal [] s.legal_cards;
      ignore
        (expect_code 403 srv
           (play_msg s.current_player (List.hd s.player_hand))) );
    ( "next round begins after the delay" >:: fun _ ->
      let srv = play_trick (full_game ()) in
      Unix.sleepf 3.1;
      let s = state srv 0 in
      assert_bool "playing again" (not s.round_over);
      assert_equal 1 s.round_number;
      assert_equal [ None; None; None; None ] s.table );
    ( "a leaver is replaced by a ghost" >:: fun _ ->
      let srv = expect_code 200 (full_game ()) (leave_msg 1) in
      assert_equal "Ghost of B" (List.nth (state srv 0).names 1);
      expect_error "unknown player id" srv (state_msg 1) );
  ]

let () =
  run_test_tt_main
    ("server" >::: [ "lobby" >::: lobby_tests; "game" >::: game_tests ])