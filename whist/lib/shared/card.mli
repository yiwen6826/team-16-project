type rank =
  | Number of int
  | Jack
  | Queen
  | King
  | Ace

type suit =
  | Hearts
  | Spades
  | Diamonds
  | Clubs

type card = {
  suit : suit;
  rank : rank;
}

val max_card : card option array -> suit -> suit -> int
(* given an array of cards, trump suit, and current suit, returns the index of
   the card with the greatest value *)

val full_deck : card array
(* sorted deck of standard cards *)

val card_of_string : string -> card
(** get string representation of card *)

val string_of_suit : suit -> bool -> string
(** get string of suit *)

val string_of_rank : rank -> string
(** get string of rank *)

val rank_value : rank -> int

val string_of_card : card -> string
(** get string of card for converting to JSON *)

val suit_name : suit -> string
(** convert from suit to string for display *)

val suit_symbol : suit -> string
(** convert from suit to ascii symbol *)

val is_red_suit : suit -> bool

val suit_sort_order : suit -> int
(** order cards by suit for convinient display *)

val sort_hand : card list -> card list
(** sort hand for better UX *)