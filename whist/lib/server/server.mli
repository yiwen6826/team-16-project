type lobby_player

type game

type lobby = {
  seats : lobby_player option array;
  next_join_id : int;
  first_join_at : float option;
  bot_mode : int;
}

type server =
  | Lobby of lobby
  | Playing of game

val handle_json :
  seed:int ->
  server ->
  Yojson.Safe.t ->
  server * (Yojson.Safe.t, string) result
(** [handle_json ~seed srv msg] applies any due timer, then handles [msg].
    Returns the new server and either a reply or an error message. *)

val run : ?static_dir:string -> int -> 'a