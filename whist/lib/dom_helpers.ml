open Js_of_ocaml

let doc = Dom_html.document
let text s = (doc##createTextNode (Js.string s) :> Dom.node Js.t)

let el tag ?(cls = "") ?(attrs = []) children =
  let node = doc##createElement (Js.string tag) in
  if cls <> "" then node##.className := Js.string cls;
  List.iter (fun (k, v) -> node##setAttribute (Js.string k) (Js.string v)) attrs;
  List.iter (fun c -> Dom.appendChild node c) children;
  (node :> Dom.node Js.t)

let make_button ?(cls = "") ?(disabled = false) ?(attrs = []) ~on_click children
    =
  let btn = Dom_html.createButton ~_type:(Js.string "button") doc in
  if cls <> "" then btn##.className := Js.string cls;
  btn##.disabled := Js.bool disabled;
  List.iter (fun (k, v) -> btn##setAttribute (Js.string k) (Js.string v)) attrs;
  List.iter (fun c -> Dom.appendChild btn c) children;
  btn##.onclick :=
    Dom_html.handler (fun ev ->
        Dom_html.stopPropagation ev;
        on_click ();
        Js._true);
  btn

let svg_ns = Js.string "http://www.w3.org/2000/svg"

let svg_el tag attrs children =
  let node = doc##createElementNS svg_ns (Js.string tag) in
  List.iter (fun (k, v) -> node##setAttribute (Js.string k) (Js.string v)) attrs;
  List.iter (fun c -> Dom.appendChild node c) children;
  (node :> Dom.node Js.t)

let icon_svg ?(cls = "icon-svg") paths =
  svg_el "svg"
    [
      ("class", cls);
      ("viewBox", "0 0 24 24");
      ("fill", "none");
      ("stroke", "currentColor");
      ("stroke-width", "2");
      ("stroke-linecap", "round");
      ("stroke-linejoin", "round");
      ("aria-hidden", "true");
    ]
    paths

let icon_book () =
  icon_svg
    [
      svg_el "path" [ ("d", "M2 3h6a4 4 0 0 1 4 4v14a3 3 0 0 0-3-3H2z") ] [];
      svg_el "path" [ ("d", "M22 3h-6a4 4 0 0 0-4 4v14a3 3 0 0 1 3-3h7z") ] [];
    ]

let icon_close () =
  icon_svg ~cls:"icon-svg-md"
    [
      svg_el "path" [ ("d", "M18 6 6 18") ] [];
      svg_el "path" [ ("d", "m6 6 12 12") ] [];
    ]

let icon_logout () =
  icon_svg ~cls:"icon-svg-sm"
    [
      svg_el "path" [ ("d", "M9 21H5a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2h4") ] [];
      svg_el "polyline" [ ("points", "16 17 21 12 16 7") ] [];
      svg_el "line" [ ("x1", "21"); ("y1", "12"); ("x2", "9"); ("y2", "12") ] [];
    ]
