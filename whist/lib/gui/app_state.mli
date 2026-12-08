open Js_of_ocaml
open Whist

(** keep track of pre and post game phases *)
type phase =
  | Lobby
  | Playing
  | Trick_complete of int
  | Game_complete

(** keep track of seat each of the other players maps to for rendering *)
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
(** keep track of game data for display *)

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
(** app state for renderer to have everything it needs *)

val state : app_state
(** retrieve state *)

val hand_button_slots : Dom_html.buttonElement Js.t list ref
(** mutable refs for state *)

val render_ref : (unit -> unit) ref
(* mutable ref for state *)

val render : unit -> unit
(** called to re-render the gui *)

val team_name : int -> string
(** convert from team id to team name *)

val seat_display_name : int -> string
(** convert from player id to player name *)

val rel_seat_for : int -> int -> rel_seat
(** Counterclockwise order around the table from South (viewer uid = 0): 0 ->
    South (bottom), 1 -> East (right), 2 -> North (top), 3 -> West (left). *)

val uid_for_rel_seat : int -> rel_seat -> int
(** get player id from seat *)

val rel_seat_class : rel_seat -> string
(** get styling class for seat *)

val initials_for : int -> string
(** display initials for other players *)

val suit_of_comms : string -> Card.suit
(** [suit_of_comms s] parses a suit sent by the server. *)

val hand_of : Comms.state_son -> Card.card list
(** [hand_of snap] is the local player's hand. *)

val table_at : Comms.state_son -> int -> Card.card option
(** [table_at snap uid] is the card seat [uid] has on the table, if any. *)

val is_card_legal : Comms.state_son -> Card.card -> bool
(** [is_card_legal snap card] is true if the server lists [card] as playable. *)

val count_table_cards : Comms.state_son -> int
(** get number of cards for rendering *)

val current_round_turn_status : Comms.state_son -> string
(** get other players action string *)
