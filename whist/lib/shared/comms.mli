type state_son = {
  game_started : bool;
  bot_mode : int;
      (* lobby setting: Bot.next_move vs Bot.smart_move vs Bot.counting_move*)
  round_over : bool; (* 4th card played, end_round done, table not reset *)
  game_over : bool;
  trump : string;
  player_hand : string list; (* the requesting player's hand *)
  table : string option list; (* seat-indexed: 4 entries, None = no card *)
  current_suit : string option;
  legal_cards : string list; (* subset of player_hand the server will accept *)
  hand_sizes : int list; (* seat-indexed *)
  names : string list; (* seat-indexed; open lobby seats have an empty name *)
  round_number : int;
  current_player : int;
  team_0_score : int;
  team_1_score : int;
  round_winner : int; (* -1 until a round has ended *)
}
[@@deriving yojson]

type leave_son = { leaving : int } [@@deriving yojson]
type start_son = { starting : int } [@@deriving yojson]
type join_son = { name : string } [@@deriving yojson]
type peek_son = { peek : bool } [@@deriving yojson]

(* Sent by a seated player to pick the bot strategy while in the lobby. *)
type bot_mode_son = {
  me : int;
  bot_mode : int;
}
[@@deriving yojson]

type req_son = { player_id : int } [@@deriving yojson]

type get_pid_son = {
  your_id : int;
  seat : int;
}
[@@deriving yojson]
(* The join ID is used in requests. The seat is its position at the table. *)

type est_ip_son = { my_ip : string } [@@deriving yojson]

type play_card_son = {
  me : int;
  card : string;
}
[@@deriving yojson]

type play_resp_son = {
  code : int;
  message : string;
}
[@@deriving yojson]
