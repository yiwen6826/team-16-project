open Whist

val play_human_card : Card.card -> unit
(**[play_human_card card] asks the server to play [card]. A rejected move is
   shown in the error banner.*)

val join : unit -> unit
(**[join ()] joins the game under [App_state.state.player_name], then starts
   polling the server.*)

val start_lobby_watch : unit -> unit
(**[start_lobby_watch ()] shows who has joined while the player has no seat yet.
   Call it once when the page loads.*)

val set_bot_mode : int -> unit
(**[set_bot_mode bot_mode] asks the server to fill empty seats with classic (0),
   smart (1), or counting (2) bots. Only works in the lobby.*)

val start_game_now : unit -> unit
(** [start_game_now ()] asks the server to fill open seats with bots and start.
*)

val return_to_lobby : unit -> unit
(** [return_to_lobby ()] gives up the player's seat and returns to the join
    screen once the server confirms. *)

(* val start_new_deal : ?from_lobby:bool -> unit -> unit (disabled) *)
