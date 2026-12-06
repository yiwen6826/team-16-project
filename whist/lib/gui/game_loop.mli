open Whist

val play_human_card : Card.card -> unit
(**[play_human_card card] asks the server to play [card]. A rejected move is
   shown in the error banner.*)

val join : unit -> unit
(**[join ()] joins the game under [App_state.state.player_name], then starts
   polling the server.*)

val start_lobby_watch : unit -> unit
(**[start_lobby_watch ()] shows who has joined while the player has no seat
   yet. Call it once when the page loads.*)

val set_smart_bots : bool -> unit
(**[set_smart_bots smart] asks the server to fill empty seats with smart
   ([true]) or classic ([false]) bots. Only works in the lobby.*)

val return_to_lobby : unit -> unit
(**[return_to_lobby ()] stops polling and returns to the lobby screen. The
   server seat is not released.*)

(* val start_new_deal : ?from_lobby:bool -> unit -> unit  (disabled) *)