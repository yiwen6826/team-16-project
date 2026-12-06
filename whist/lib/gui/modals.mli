open Js_of_ocaml
open Whist

val render_rules_modal : unit -> Dom.node Js.t option
(**[render_rules_modal ()] renders the rules modal. Returns [Some dialog] if the
   modal is open, [None] otherwise.*)

val render_last_trick_modal : Whist.Card.suit -> Dom.node Js.t option
(**[render_last_trick_modal ()] renders the last trick modal. Returns
   [Some dialog] if the modal is open, [None] otherwise.*)

val render_confirm_exit_modal : unit -> Dom.node Js.t option
(**[render_confirm_exit_modal ()] renders the exit modal. Returns [Some dialog]
   if the modal is open, [None] otherwise.*)
