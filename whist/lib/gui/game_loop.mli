open Whist

val play_human_card : Card.card -> unit
(**[play_human_card card] plays a legal card.*)

val return_to_lobby : unit -> unit
(**[return_to_lobby ()] returns the player to the lobby.*)

val start_new_deal : ?from_lobby:bool -> unit -> unit
(**[start_new_deal ?from_lobby ()] deals a new round. Returns an error message
   if new deal is started from the lobby.*)
