open Js_of_ocaml
open Whist

val render_card_back : size:string -> Dom.node Js.t
(** [render_card_back ~size] renders a face-down card back element with size
    suffix [size] (e.g. ["xs"], ["sm"]). *)

val render_static_card :
  Card.card -> is_trump:bool -> compact:bool -> winning:bool -> Dom.node Js.t
(** [render_static_card card ~is_trump ~compact ~winning] renders a
    non-interactive playing card for the trick arena or last-round modal. *)

val render_interactive_card :
  Card.card -> is_trump:bool -> disabled:bool -> Dom_html.buttonElement Js.t
(** [render_interactive_card card ~is_trump ~disabled] renders a clickable card
    button in the player's hand that submits [card] when played. *)

val render_player_plaque :
  uid:int ->
  rel_seat:App_state.rel_seat ->
  card_count:int ->
  active:bool ->
  Dom.node Js.t
(** [render_player_plaque ~uid ~rel_seat ~card_count ~active] renders the
    nameplate badge for seat [uid] positioned at [rel_seat]. *)
