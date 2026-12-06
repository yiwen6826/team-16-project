(* open Js_of_ocaml
open Whist

val render_table : Model.state -> Dom.node Js.t
(**[render_table st] renders the Whist table for the local player given the
   current game state [st].*) *)

open Js_of_ocaml
open Whist

val render_table : Comms.state_son -> Dom.node Js.t
(**[render_table snap] renders the Whist table for the local player given the
   latest server snapshot [snap].*)