open Js_of_ocaml

val doc : Dom_html.document Js.t
(** [doc] is the browser's active HTML document. *)

val text : string -> Dom.node Js.t
(** [text s] creates a DOM text node containing [s]. *)

val el :
  string ->
  ?cls:string ->
  ?attrs:(string * string) list ->
  Dom.node Js.t list ->
  Dom.node Js.t
(** [el tag ?cls ?attrs children] creates an HTML element with tag [tag],
    optional CSS class string [cls], attribute pairs [attrs], and child nodes
    [children]. *)

val make_button :
  ?cls:string ->
  ?disabled:bool ->
  ?attrs:(string * string) list ->
  on_click:(unit -> unit) ->
  Dom.node Js.t list ->
  Dom_html.buttonElement Js.t
(** [make_button ?cls ?disabled ?attrs ~on_click children] creates a button
    element whose click handler stops event propagation and invokes
    [on_click ()]. *)

val icon_book : unit -> Dom.node Js.t
(** [icon_book ()] renders an inline SVG book icon for the Rules button. *)

val icon_close : unit -> Dom.node Js.t
(** [icon_close ()] renders an inline SVG close icon for modal headers. *)

val icon_logout : unit -> Dom.node Js.t
(** [icon_logout ()] renders an inline SVG leave/exit icon for returning to the
    lobby. *)
