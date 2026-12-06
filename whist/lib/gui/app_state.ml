open Js_of_ocaml
open Whist

(* BOTS (disabled)
type bot_mode =
  | Smart_bot
  | Classic_bot
*)

type phase =
  | Lobby
  | Playing
  | Trick_complete of int
  | Game_complete

type rel_seat =
  | South
  | East
  | North
  | West

type trick_record = {
  trick_number : int;
  round_suit : Card.suit;
  winner_uid : int;
  winning_team : int;
  plays : (int * Card.card) list;
}

type app_state = {
  mutable phase : phase;
  mutable snapshot : Comms.state_son option;
  mutable my_pid : int;
  mutable join_id : int;
  mutable joined : bool;
  mutable seat_request_pending : bool;
  mutable disconnected : bool;
  mutable player_name : string;
  mutable names : string list;
  (* SEED / BOTS (disabled):
  mutable seed_text : string;
  mutable active_seed : int;
  mutable bot_mode : bot_mode; *)
  mutable last_round_suit : Card.suit option;
  mutable tricks_won : int array;
  mutable last_trick : trick_record option;
  mutable status_message : string;
  mutable error_banner : string option;
  mutable rules_open : bool;
  mutable last_trick_open : bool;
  mutable gen : int;
}

let state : app_state =
  {
    phase = Lobby;
    snapshot = None;
    my_pid = 0;
    join_id = 0;
    joined = false;
    seat_request_pending = false;
    disconnected = false;
    player_name = "";
    names = [];
    (* seed_text = ""; active_seed = 0; bot_mode = Smart_bot; *)
    last_round_suit = None;
    tricks_won = [| 0; 0; 0; 0 |];
    last_trick = None;
    status_message = "";
    error_banner = None;
    rules_open = false;
    last_trick_open = false;
    gen = 0;
  }

let hand_button_slots : Dom_html.buttonElement Js.t list ref = ref []
let render_ref : (unit -> unit) ref = ref (fun () -> ())
let render () = !render_ref ()

let team_name = function
  | 0 -> "Keeton"
  | _ -> "Becker"

let seat_display_name uid =
  match List.nth_opt state.names uid with
  | Some n when String.trim n <> "" -> n
  | _ -> Printf.sprintf "Player %d" (uid + 1)

let suit_name = function
  | Card.Spades -> "Spades"
  | Card.Hearts -> "Hearts"
  | Card.Clubs -> "Clubs"
  | Card.Diamonds -> "Diamonds"

let suit_symbol = function
  | Card.Spades -> "♠"
  | Card.Hearts -> "♥"
  | Card.Clubs -> "♣"
  | Card.Diamonds -> "♦"

let is_red_suit = function
  | Card.Hearts | Card.Diamonds -> true
  | Card.Spades | Card.Clubs -> false

let rank_order = function
  | Card.Number n -> n
  | Card.Jack -> 11
  | Card.Queen -> 12
  | Card.King -> 13
  | Card.Ace -> 14

let suit_sort_order = function
  | Card.Spades -> 0
  | Card.Hearts -> 1
  | Card.Clubs -> 2
  | Card.Diamonds -> 3

let sort_hand (cards : Card.card list) : Card.card list =
  List.sort
    (fun (a : Card.card) (b : Card.card) ->
      let sd = suit_sort_order a.suit - suit_sort_order b.suit in
      if sd <> 0 then sd else rank_order a.rank - rank_order b.rank)
    cards

let court_title = function
  | Card.Jack -> Some "Knave"
  | Card.Queen -> Some "Queen"
  | Card.King -> Some "King"
  | Card.Ace -> Some "Ace"
  | Card.Number _ -> None

(** Counterclockwise order around the table from South (viewer uid = 0): 0 ->
    South (bottom), 1 -> East (right), 2 -> North (top), 3 -> West (left). *)
let rel_seat_for my_uid target_uid =
  match (target_uid - my_uid + 4) mod 4 with
  | 0 -> South
  | 1 -> East
  | 2 -> North
  | _ -> West

let uid_for_rel_seat my_uid = function
  | South -> my_uid
  | East -> (my_uid + 1) mod 4
  | North -> (my_uid + 2) mod 4
  | West -> (my_uid + 3) mod 4

let rel_seat_class = function
  | South -> "south"
  | East -> "east"
  | North -> "north"
  | West -> "west"

let initials_for uid =
  if uid = state.my_pid then "YOU"
  else
    let parts =
      seat_display_name uid |> String.split_on_char ' '
      |> List.filter (fun s -> s <> "")
    in
    let letters =
      List.map (fun s -> String.make 1 (Char.uppercase_ascii s.[0])) parts
      |> String.concat ""
    in
    let len = String.length letters in
    if len = 0 then Printf.sprintf "P%d" (uid + 1)
    else if len > 2 then String.sub letters (len - 2) 2
    else letters

(** [suit_of_comms s] parses a suit string sent by the server. It compares
    against [Card.string_of_suit] (the same function the server used to build
    the string), so the two sides cannot drift apart. *)
let suit_of_comms (s : string) : Card.suit =
  let all = [ Card.Spades; Card.Hearts; Card.Clubs; Card.Diamonds ] in
  match List.find_opt (fun x -> Card.string_of_suit x false = s) all with
  | Some x -> x
  | None -> Card.Spades

let hand_of (snap : Comms.state_son) : Card.card list =
  List.map Card.card_of_string snap.player_hand

let table_at (snap : Comms.state_son) uid : Card.card option =
  match List.nth_opt snap.table uid with
  | Some (Some s) -> Some (Card.card_of_string s)
  | _ -> None

let is_card_legal (snap : Comms.state_son) card =
  List.mem (Card.string_of_card card) snap.legal_cards

let count_table_cards (snap : Comms.state_son) =
  List.fold_left
    (fun acc c ->
      match c with
      | Some _ -> acc + 1
      | None -> acc)
    0 snap.table

(* BOTS (disabled)
let choose_bot_card info =
  match state.bot_mode with
  | Smart_bot -> Bot.smart_move info
  | Classic_bot -> Bot.next_move info
*)

let current_round_turn_status (snap : Comms.state_son) =
  let curr_uid = snap.current_player in
  if curr_uid = state.my_pid then
    match snap.current_suit with
    | None -> "Your turn to open the round"
    | Some s_str ->
        let s = suit_of_comms s_str in
        let has_suit =
          List.exists (fun (c : Card.card) -> c.suit = s) (hand_of snap)
        in
        if has_suit then Printf.sprintf "Your turn — follow %s" (suit_name s)
        else "Your turn — play any card"
  else Printf.sprintf "%s is considering a card…" (seat_display_name curr_uid)

(* open Js_of_ocaml
open Whist

type bot_mode =
  | Smart_bot
  | Classic_bot

type phase =
  | Lobby
  | Playing
  | Trick_complete of int
  | Game_complete

type rel_seat =
  | South
  | East
  | North
  | West

type trick_record = {
  trick_number : int;
  round_suit : Card.suit;
  winner_uid : int;
  winning_team : int;
  plays : (int * Card.card) list;
}

type app_state = {
  mutable phase : phase;
  mutable model : Model.state option;
  mutable player_name : string;
  mutable seed_text : string;
  mutable active_seed : int;
  mutable bot_mode : bot_mode;
  mutable tricks_won : int array;
  mutable last_trick : trick_record option;
  mutable status_message : string;
  mutable error_banner : string option;
  mutable rules_open : bool;
  mutable last_trick_open : bool;
  mutable gen : int;
}

let state : app_state =
  {
    phase = Lobby;
    model = None;
    player_name = "";
    seed_text = "";
    active_seed = 0;
    bot_mode = Smart_bot;
    tricks_won = [| 0; 0; 0; 0 |];
    last_trick = None;
    status_message = "";
    error_banner = None;
    rules_open = false;
    last_trick_open = false;
    gen = 0;
  }

let hand_button_slots : Dom_html.buttonElement Js.t list ref = ref []
let render_ref : (unit -> unit) ref = ref (fun () -> ())
let render () = !render_ref ()

let team_name = function
  | 0 -> "Keeton"
  | _ -> "Becker"

let seat_display_name uid =
  match uid with
  | 0 ->
      let trimmed = String.trim state.player_name in
      if trimmed = "" then "Guest Player" else trimmed
  | 1 -> "Lady Rose"
  | 2 -> "Count Bethe"
  | _ -> "Duchess Cook"

let suit_name = function
  | Card.Spades -> "Spades"
  | Card.Hearts -> "Hearts"
  | Card.Clubs -> "Clubs"
  | Card.Diamonds -> "Diamonds"

let suit_symbol = function
  | Card.Spades -> "♠"
  | Card.Hearts -> "♥"
  | Card.Clubs -> "♣"
  | Card.Diamonds -> "♦"

let is_red_suit = function
  | Card.Hearts | Card.Diamonds -> true
  | Card.Spades | Card.Clubs -> false

let rank_order = function
  | Card.Number n -> n
  | Card.Jack -> 11
  | Card.Queen -> 12
  | Card.King -> 13
  | Card.Ace -> 14

let suit_sort_order = function
  | Card.Spades -> 0
  | Card.Hearts -> 1
  | Card.Clubs -> 2
  | Card.Diamonds -> 3

let sort_hand (cards : Card.card list) : Card.card list =
  List.sort
    (fun (a : Card.card) (b : Card.card) ->
      let sd = suit_sort_order a.suit - suit_sort_order b.suit in
      if sd <> 0 then sd else rank_order a.rank - rank_order b.rank)
    cards

let court_title = function
  | Card.Jack -> Some "Knave"
  | Card.Queen -> Some "Queen"
  | Card.King -> Some "King"
  | Card.Ace -> Some "Ace"
  | Card.Number _ -> None

(** Counterclockwise order around the table from South (viewer uid = 0): 0 ->
    South (bottom), 1 -> East (right), 2 -> North (top), 3 -> West (left). *)
let rel_seat_for my_uid target_uid =
  match (target_uid - my_uid + 4) mod 4 with
  | 0 -> South
  | 1 -> East
  | 2 -> North
  | _ -> West

let uid_for_rel_seat my_uid = function
  | South -> my_uid
  | East -> (my_uid + 1) mod 4
  | North -> (my_uid + 2) mod 4
  | West -> (my_uid + 3) mod 4

let rel_seat_class = function
  | South -> "south"
  | East -> "east"
  | North -> "north"
  | West -> "west"

let initials_for uid =
  if uid = 0 then "YOU"
  else
    let parts =
      seat_display_name uid |> String.split_on_char ' '
      |> List.filter (fun s -> s <> "")
    in
    let letters =
      List.map (fun s -> String.make 1 (Char.uppercase_ascii s.[0])) parts
      |> String.concat ""
    in
    let len = String.length letters in
    if len = 0 then Printf.sprintf "P%d" (uid + 1)
    else if len > 2 then String.sub letters (len - 2) 2
    else letters

let is_card_legal st player card =
  try Model.valid_move st player card
  with
  | Exceptions.OutOfOrder | Exceptions.CardNotHeld | Exceptions.IllegalCard ->
    false

let count_table_cards (table : Model.table) =
  Array.fold_left
    (fun acc c ->
      match c with
      | Some _ -> acc + 1
      | None -> acc)
    0 table

let choose_bot_card info =
  match state.bot_mode with
  | Smart_bot -> Bot.smart_move info
  | Classic_bot -> Bot.next_move info

let current_round_turn_status st =
  let p0 = Model.get_player_by_id st 0 in
  let info = Model.get_player_view st p0 in
  let curr_uid = info.pi_current_player in
  if curr_uid = 0 then
    match info.pi_current_suit with
    | None -> "Your turn to open the round"
    | Some s ->
        let has_suit =
          List.exists (fun (c : Card.card) -> c.suit = s) info.pi_current_cards
        in
        if has_suit then Printf.sprintf "Your turn — follow %s" (suit_name s)
        else "Your turn — play any card"
  else Printf.sprintf "%s is considering a card…" (seat_display_name curr_uid) *)
