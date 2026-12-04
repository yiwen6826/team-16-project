type state_son = {
	game_started : bool;
	trump : string;
	player_hand : string list;
	table : string list;
	round_number : int;
	current_player : int;
	team_0_score : int;
	team_1_score : int;
	round_winner : int;
	round_over : bool;
	game_over : bool;
}
[@@deriving yojson]

type req_son = {
	player_id : int;
}
[@@deriving yojson]

type get_pid_son = {
	your_id : int;
}
[@@deriving yojson]

type est_ip_son = {
	my_ip : string
}
[@@deriving yojson]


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