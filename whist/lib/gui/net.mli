open Whist

val fetch_pid : string -> (Comms.get_pid_son, string) result Lwt.t
(** [fetch_pid name] joins the game under [name] and returns its join ID and
    seat. *)

val fetch_state : int -> (Comms.state_son, string) result Lwt.t
(** [fetch_state join_id] fetches the state for the player with [join_id]. *)

val fetch_lobby : unit -> (Comms.state_son, string) result Lwt.t
(** [fetch_lobby ()] is a read-only view of the lobby for someone with no seat
    yet. It is an error ("game already started") once the game is under way. *)

val set_bot_mode : int -> int -> (Comms.play_resp_son, string) result Lwt.t
(** [set_bot_mode join_id bot_mode] sets the lobby's bot strategy (0 = classic,
    1 = smart, 2 = counting). *)

val start_game : int -> (Comms.play_resp_son, string) result Lwt.t
(** [start_game join_id] asks the server to start and fill open seats with bots.
*)

val send_move : int -> string -> (Comms.play_resp_son, string) result Lwt.t
(** [send_move join_id card] asks the server to play [card] for that player. *)

val leave : int -> (Comms.play_resp_son, string) result Lwt.t
(** [leave join_id] opens the player's seat in the lobby. During play, a bot
    takes over their seat. *)
