open OUnit2
open Js_of_ocaml
open Whist
open Gui
open App_state

(* ---------- fake browser ---------- *)

let fake name args =
  Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global "fake") name args

let int_arg n = Js.Unsafe.inject n
let str_arg s = Js.Unsafe.inject (Js.string s)
let pending () : int = fake "pending" [||]
let body () = Js.to_string (fake "body" [||])
let tick () : unit = fake "tick" [||]
let respond ?(status = 200) text : unit =
  fake "respond" [| int_arg status; str_arg text |]
let click node : unit = fake "click" [| Js.Unsafe.inject node |]

(* ---------- DOM queries ---------- *)

let prop n k = Js.Unsafe.get n k
let children n = Array.to_list (Js.to_array (prop n "childNodes"))
let rec all n = n :: List.concat_map all (children (Js.Unsafe.coerce n))

let class_of n =
  Js.Optdef.case (prop n "className") (fun () -> "") Js.to_string

let has_class c n = List.mem c (String.split_on_char ' ' (class_of n))
let by_class c root = List.filter (has_class c) (all (Js.Unsafe.coerce root))

let attr n k =
  Js.Optdef.to_option (Js.Unsafe.get (prop n "attributes") (Js.string k))
  |> Option.map Js.to_string

let rec text_of n =
  let own =
    Js.Optdef.case (prop n "text") (fun () -> "") Js.to_string
  in
  own ^ String.concat "" (List.map text_of (children n))

(* ---------- fixtures ---------- *)

let card rank suit = { Card.rank; suit }
let cs = Card.string_of_card
let ss s = Card.string_of_suit s false
let ace_s = card Card.Ace Card.Spades
let two_h = card (Card.Number 2) Card.Hearts
let king_h = card Card.King Card.Hearts

let snap : Comms.state_son =
  {
    names = [ "Ada Lovelace"; "Bob"; "Cy"; "Dee" ];
    game_started = true;
    game_over = false;
    round_over = false;
    round_winner = -1;
    round_number = 0;
    current_player = 0;
    current_suit = None;
    trump = ss Card.Clubs;
    table = [ None; None; None; None ];
    player_hand = [ cs king_h; cs ace_s; cs two_h ];
    legal_cards = [ cs king_h; cs ace_s; cs two_h ];
    hand_sizes = [ 3; 3; 3; 3 ];
    team_0_score = 0;
    team_1_score = 0;
    bot_mode = 0;
  }

let finished_round =
  {
    snap with
    round_over = true;
    round_winner = 2;
    current_suit = Some (ss Card.Hearts);
    table = List.map (fun c -> Some (cs c)) [ two_h; two_h; king_h; two_h ];
  }

let json s = Yojson.Safe.to_string (Comms.state_son_to_yojson s)

let reply code message =
  Yojson.Safe.to_string (Comms.play_resp_son_to_yojson { code; message })

let str s = s
let num = string_of_int

let opt = function
  | None -> "None"
  | Some s -> "Some " ^ s

let renders = ref 0

let reset () =
  (fake "reset" [||] : unit);
  renders := 0;
  render_ref := (fun () -> incr renders);
  hand_button_slots := [];
  state.gen <- state.gen + 1;
  state.phase <- Lobby;
  state.snapshot <- None;
  state.my_pid <- 0;
  state.join_id <- 0;
  state.joined <- false;
  state.seat_request_pending <- false;
  state.disconnected <- false;
  state.player_name <- "";
  state.names <- [];
  state.last_round_suit <- None;
  state.tricks_won <- [| 0; 0; 0; 0 |];
  state.last_trick <- None;
  state.status_message <- "";
  state.error_banner <- None;
  state.rules_open <- false;
  state.confirm_exit_open <- false;
  state.last_trick_open <- false

(* Join as seat 0 with id 42 and deliver the first snapshot. *)
let seated ?(first = snap) () =
  state.player_name <- "  Ada  ";
  Game_loop.join ();
  respond
    (Yojson.Safe.to_string
       (Comms.get_pid_son_to_yojson { your_id = 42; seat = 0 }));
  respond (json first)

(* Let the poll timer fire and answer the request it makes. *)
let poll ?status text =
  tick ();
  respond ?status text

(* ---------- tests ---------- *)

(* Every test starts from a clean app state and fake browser. *)
let case name f =
  name >:: fun _ ->
  reset ();
  f ()

let check_str expected actual = assert_equal ~printer:str expected actual
let check_int expected actual = assert_equal ~printer:num expected actual
let check_opt expected actual = assert_equal ~printer:opt expected actual
let check b = assert_bool "condition was false" b

let app_state_tests =
  "app_state"
  >::: [
         case "sort_hand orders by suit, then rank" (fun () ->
             let ten_s = card (Card.Number 10) Card.Spades in
             let two_d = card (Card.Number 2) Card.Diamonds in
             assert_equal
               [ ten_s; ace_s; two_h; king_h; two_d ]
               (Card.sort_hand [ two_d; king_h; ace_s; two_h; ten_s ]));
         case "relative seats round-trip for every viewer" (fun () ->
             for me = 0 to 3 do
               for uid = 0 to 3 do
                 check_int uid (uid_for_rel_seat me (rel_seat_for me uid))
               done
             done;
             assert_equal East (rel_seat_for 3 0));
         case "display names fall back when blank or missing" (fun () ->
             state.names <- [ "Ada"; "   " ];
             check_str "Ada" (seat_display_name 0);
             check_str "Player 2" (seat_display_name 1);
             check_str "Player 4" (seat_display_name 3));
         case "initials" (fun () ->
             state.names <- [ "me"; "mary jane watson"; "  bob "; "" ];
             check_str "YOU" (initials_for 0);
             check_str "MJ" (initials_for 1);
             check_str "B" (initials_for 2);
             check_str "P4" (initials_for 3));
         case "suits parse from the server format" (fun () ->
             List.iter
               (fun s -> assert_equal s (suit_of_comms (ss s)))
               [ Card.Spades; Card.Hearts; Card.Clubs; Card.Diamonds ];
             assert_equal Card.Spades (suit_of_comms "nonsense"));
         case "table and legality helpers" (fun () ->
             let s = { finished_round with legal_cards = [ cs two_h ] } in
             assert_equal (Some king_h) (table_at s 2);
             assert_equal None (table_at s 9);
             check_int 4 (count_table_cards s);
             check_int 0 (count_table_cards snap);
             check (is_card_legal s two_h);
             check (not (is_card_legal s ace_s)));
         case "turn status" (fun () ->
             state.names <- snap.names;
             let status s = current_round_turn_status s in
             let led suit = { snap with current_suit = Some (ss suit) } in
             check_str "Your turn to open the round" (status snap);
             check_str "Your turn — follow Hearts" (status (led Card.Hearts));
             check_str "Your turn — play any card" (status (led Card.Diamonds));
             check_str "Bob is considering a card…"
               (status { snap with current_player = 1 }));
       ]

let game_loop_tests =
  "game_loop"
  >::: [
         case "join sends the trimmed name and takes the seat" (fun () ->
             state.player_name <- "  Ada  ";
             Game_loop.join ();
             Game_loop.join ();
             check_int 1 (pending ());
             check_str {|{"name":"Ada"}|} (body ());
             respond {|{"your_id":42,"seat":0}|};
             respond (json snap);
             check state.joined;
             check_int 42 state.join_id;
             assert_equal Playing state.phase);
         case "a rejected join shows why" (fun () ->
             Game_loop.join ();
             respond ~status:400 "table full";
             check (not state.joined);
             check (not state.seat_request_pending);
             check_opt (Some "Could not join: table full") state.error_banner);
         case "bad JSON is reported, not raised" (fun () ->
             Game_loop.join ();
             respond "{oops";
             check (not state.joined);
             check (state.error_banner <> None));
         case "a finished round is scored once, then collected" (fun () ->
             seated ();
             poll (json finished_round);
             assert_equal Playing state.phase;
             assert_equal [| 0; 0; 1; 0 |] state.tricks_won;
             let t = Option.get state.last_trick in
             check_int 2 t.winner_uid;
             check_int 0 t.winning_team;
             assert_equal Card.Hearts t.round_suit;
             check_int 4 (List.length t.plays);
             tick ();
             assert_equal (Trick_complete 2) state.phase;
             check_str "Cy (Keeton) wins the round" state.status_message;
             respond (json { finished_round with team_0_score = 1 });
             assert_equal [| 0; 0; 1; 0 |] state.tricks_won);
         case "game over names the winning team" (fun () ->
             seated ();
             poll
               (json
                  {
                    finished_round with
                    game_over = true;
                    team_0_score = 5;
                    team_1_score = 8;
                  });
             tick ();
             assert_equal Game_complete state.phase;
             check_str "Becker wins the 13-round game (8–5)"
               state.status_message);
         case "an unchanged snapshot does not re-render" (fun () ->
             seated ();
             let before = !renders in
             poll (json snap);
             check_int before !renders);
         case "playing a card sends it and shows a rejection" (fun () ->
             seated ();
             tick ();
             respond (json snap);
             Game_loop.play_human_card ace_s;
             check_str
               (Yojson.Safe.to_string
                  (Comms.play_card_son_to_yojson { me = 42; card = cs ace_s }))
               (body ());
             respond (reply 400 "not your turn");
             check_opt (Some "not your turn") state.error_banner);
         case "no card is sent outside play" (fun () ->
             Game_loop.play_human_card ace_s;
             check_int 0 (pending ()));
         case "leaving returns to the lobby only once confirmed" (fun () ->
             seated ();
             Game_loop.return_to_lobby ();
             check state.joined;
             respond (reply 200 "ok");
             check (not state.joined);
             assert_equal Lobby state.phase;
             check (state.snapshot = None);
             check (state.names = []));
         case "a refused leave keeps the seat" (fun () ->
             seated ();
             Game_loop.return_to_lobby ();
             respond (reply 400 "no");
             check state.joined;
             check_opt (Some "Could not leave the game: no") state.error_banner);
         case "lobby watch stops once the game has started" (fun () ->
             Game_loop.start_lobby_watch ();
             respond ~status:400 "game already started";
             tick ();
             check_int 0 (pending ());
             check (state.error_banner <> None));
         case "connection banner clears when polling recovers" (fun () ->
             seated ();
             poll ~status:0 "";
             check state.disconnected;
             poll (json snap);
             check (not state.disconnected);
             check_opt None state.error_banner);
       ]

let view_tests =
  "views"
  >::: [
         case "static card classes and label" (fun () ->
             let n =
               Js.Unsafe.coerce
                 (Cards_view.render_static_card two_h ~is_trump:true
                    ~compact:true ~winning:true)
             in
             List.iter
               (fun c -> assert_bool c (has_class c n))
               [ "is-red"; "is-trump"; "is-compact"; "is-winning" ];
             check_opt (Some "2 of Hearts (trump)") (attr n "aria-label"));
         case "hand is sorted and only legal cards are enabled" (fun () ->
             let s = { snap with legal_cards = [ cs two_h ] } in
             seated ~first:s ();
             let root = Js.Unsafe.coerce (Table_view.render_table s) in
             assert_equal
               [
                 Some "A of Spades, not playable right now";
                 Some "2 of Hearts, play card";
                 Some "K of Hearts, not playable right now";
               ]
               (List.map
                  (fun c -> attr c "aria-label")
                  (by_class "playing-card" root));
             check_int 3 (List.length !hand_button_slots));
         case "topbar caps the round number at 13" (fun () ->
             state.phase <- Game_complete;
             state.snapshot <- Some { snap with round_number = 13 };
             let bar = Js.Unsafe.coerce (Topbar_view.render_topbar ()) in
             let meta = List.hd (by_class "score-center-meta" bar) in
             check_str "Round 13 of 13" (text_of (List.hd (children meta))));
         case "lobby error banner" (fun () ->
             state.error_banner <- Some "boom";
             let root = Js.Unsafe.coerce (Lobby_view.render_lobby ()) in
             check_str "boom" (text_of (List.hd (by_class "lobby-alert" root))));
         case "modals only render when open" (fun () ->
             check (Modals.render_rules_modal () = None);
             check (Modals.render_confirm_exit_modal () = None);
             check (Modals.render_last_trick_modal Card.Clubs = None));
         case "rules modal closes from its button" (fun () ->
             state.rules_open <- true;
             let m =
               Js.Unsafe.coerce (Option.get (Modals.render_rules_modal ()))
             in
             click (List.hd (by_class "modal-close" m));
             check (not state.rules_open);
             check_int 1 !renders);
         case "exit dialog is labelled by its own heading" (fun () ->
             state.confirm_exit_open <- true;
             let m =
               Js.Unsafe.coerce
                 (Option.get (Modals.render_confirm_exit_modal ()))
             in
             let id = Option.get (attr m "aria-labelledby") in
             check
               (List.exists
                  (fun n ->
                    Js.Optdef.test (prop n "attributes")
                    && attr n "id" = Some id)
                  (all m)));
       ]

let () =
  run_test_tt_main ("gui" >::: [ app_state_tests; game_loop_tests; view_tests ])