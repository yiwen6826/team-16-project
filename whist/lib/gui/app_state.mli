open Js_of_ocaml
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

val state : app_state
val hand_button_slots : Dom_html.buttonElement Js.t list ref
val render_ref : (unit -> unit) ref
val render : unit -> unit
val team_name : int -> string
val seat_display_name : int -> string
val suit_name : Card.suit -> string
val suit_symbol : Card.suit -> string
val is_red_suit : Card.suit -> bool
val rank_order : Card.rank -> int
val suit_sort_order : Card.suit -> int
val sort_hand : Card.card list -> Card.card list
val court_title : Card.rank -> string option
val rel_seat_for : int -> int -> rel_seat
val uid_for_rel_seat : int -> rel_seat -> int
val rel_seat_class : rel_seat -> string
val initials_for : int -> string
val is_card_legal : Model.state -> Model.player -> Card.card -> bool
val count_table_cards : Model.table -> int
val choose_bot_card : Model.player_information -> Card.card
val current_round_turn_status : Model.state -> string
