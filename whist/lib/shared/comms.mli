type state_son = {
	trump : string;
	player_hand : string list;
	table : string list;
	round_number : int;
	current_player : int;
	team_0_score : int;
	team_1_score : int;
	round_winner : int;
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
