type hand
(** Rep. Invariant - in whist, the number of cards in a hand in always >=0 and
    <= 13 AF : any [None] represents a lack of a card, whereas a [Some card] is
    an existing card of some valid suit and rank *)

type table
(* array of four cards that may be in play*)

type player
(* contains state info about player *)

type player_information = {
  pi_current_suit : Card.suit option;
  pi_trump : Card.suit;
  pi_current_cards : hand;
  pi_table : table;
  pi_team : int;
  pi_round_number : int;
  pi_current_player : int;
  pi_my_uid : int;
}

(** Type table (field in the state record) also uses type hand, but its RI is
    the number of cards is >=0 and <= 4 AF: same as the AF for type hand, but
    indices 0,1,2,3 correlate to the card played by players 1,2,3,4,
    respectively, such that a [None] indicates the player has not yet taken
    their turn, and a [Some card] means the player has places this card on the
    table, and {i it no longer exists in their hand} *)

type state
(* state information about game *)

val init : Random.State.t -> state
(* init new game *)

val new_round : state -> state
(* award points and reset at the end of round. precondition: all four players
   have played their cards *)

val valid_move : state -> player -> Card.card -> bool
(* checks if move is valid and raises helpful error if it is not *)

val make_move : state -> player -> Card.card -> state
(* returns new state after player plays the card. precondition: valid move has
   already been checked and returned true *)

val get_player_view : state -> player -> player_information
(* get all the information that the player should have (like only their cards
   but not others) *)

val get_current_player : state -> player
(* find out who is supposed to be playing rn *)

val get_user_id : player -> int
(* get user id of player *)

val get_player_by_id : state -> int -> player
(* get player with their id *)

val get_round_winner : state -> int
(* figure out who won the round *)

val get_team_scores : state -> int * int
(* get the scores of each team -> (team 1, team 2) *)

val end_round : state -> state
(* do cleanup for the round, ie get round winner etc *)

val string_list_of_table : table -> string list
(* get the string rep of a table *)

val string_of_hand : hand -> string list
(* get the string rep of a hand *)

val list_of_hand : hand -> Card.card list
(* get the list of all cards in a hand *)

val array_of_table : table -> Card.card option array
(* get the array of cards on the table *)

val initialize_table : Card.card option array -> table
(* create a new table based on custom cards NOT CHECKED USED FOR TESTING ONLY *)

val initialize_hand : Card.card list -> hand
(* create new hand given some cards NOT CHECKED USED FOR TESTING ONLY *)
