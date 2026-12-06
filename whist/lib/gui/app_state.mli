open Js_of_ocaml
open Whist

(* BOTS (disabled): bots now live, if at all, on the server. type bot_mode = |
   Smart_bot | Classic_bot *)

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
      (** latest state received from the server *)
  mutable my_pid : int;  (** seat assigned by the server *)
  mutable join_id : int;  (** identifier used in server requests *)
  mutable joined : bool;  (** true once the server has assigned a seat *)
  mutable seat_request_pending : bool;
  mutable disconnected : bool;  (** last poll failed *)
  mutable player_name : string;
  mutable names : string list;  (** seat names, in seat order *)
  (* SEED / BOTS (disabled): mutable seed_text : string; mutable active_seed :
     int; mutable bot_mode : bot_mode; *)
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

val suit_of_comms : string -> Card.suit
(** [suit_of_comms s] parses a suit sent by the server. *)

val hand_of : Comms.state_son -> Card.card list
(** [hand_of snap] is the local player's hand. *)

val table_at : Comms.state_son -> int -> Card.card option
(** [table_at snap uid] is the card seat [uid] has on the table, if any. *)

val is_card_legal : Comms.state_son -> Card.card -> bool
(** [is_card_legal snap card] is true if the server lists [card] as playable. *)

val count_table_cards : Comms.state_son -> int
val current_round_turn_status : Comms.state_son -> string

(* val choose_bot_card : Model.player_information -> Card.card (disabled) *)
