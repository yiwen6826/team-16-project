open Whist

val fetch_pid : string -> (Comms.get_pid_son, string) result Lwt.t
(** [fetch_pid name] joins the game under [name] and returns the seat. *)

val fetch_state : int -> (Comms.state_son, string) result Lwt.t
(** [fetch_state pid] polls the server for the state seen by seat [pid]. *)

val fetch_lobby : unit -> (Comms.state_son, string) result Lwt.t
(** [fetch_lobby ()] is a read-only view of the lobby for someone with no seat
    yet. It is an error ("game already started") once the game is under way. *)

val set_bot_mode : int -> bool -> (Comms.play_resp_son, string) result Lwt.t
(** [set_bot_mode pid smart] sets the lobby's bot strategy ([true] = smart). *)

val send_move : int -> string -> (Comms.play_resp_son, string) result Lwt.t
(** [send_move pid card] asks the server to play [card] for seat [pid]. *)

val leave : int -> (Comms.play_resp_son, string) result Lwt.t
(** [leave pid] gives up seat [pid]; the server replaces it with a bot. *)