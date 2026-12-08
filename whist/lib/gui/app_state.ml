open Js_of_ocaml
open Whist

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
  mutable last_round_suit : Card.suit option;
  mutable tricks_won : int array;
  mutable last_trick : trick_record option;
  mutable status_message : string;
  mutable error_banner : string option;
  mutable rules_open : bool;
  mutable confirm_exit_open : bool;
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
    last_round_suit = None;
    tricks_won = [| 0; 0; 0; 0 |];
    last_trick = None;
    status_message = "";
    error_banner = None;
    rules_open = false;
    confirm_exit_open = false;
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
    else if len > 2 then String.sub letters 0 2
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
        if has_suit then Printf.sprintf "Your turn — follow %s" (Card.suit_name s)
        else "Your turn — play any card"
  else Printf.sprintf "%s is considering a card…" (seat_display_name curr_uid)
