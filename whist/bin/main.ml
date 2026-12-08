open Js_of_ocaml
open Js_of_ocaml_lwt
open Lwt.Syntax
open Whist
open Gui
open Dom_helpers
open App_state
open Topbar_view
open Table_view
open Lobby_view
open Modals

(* The lobby redraws whenever someone joins. Remember where the caret was in the
   name box and put it back, so typing is not interrupted. *)
let capture_name_focus () =
  match Dom_html.getElementById_opt "player-name-input" with
  | None -> None
  | Some el ->
      let focused =
        Js.Opt.case
          Dom_html.document##.activeElement
          (fun () -> false)
          (fun a -> a == el)
      in
      if not focused then None
      else
        Js.Opt.case
          (Dom_html.CoerceTo.input el)
          (fun () -> None)
          (fun input -> Some (input##.selectionStart, input##.selectionEnd))

let restore_name_focus saved =
  match saved with
  | None -> ()
  | Some (s, e) -> (
      match Dom_html.getElementById_opt "player-name-input" with
      | None -> ()
      | Some el ->
          Js.Opt.iter (Dom_html.CoerceTo.input el) (fun input ->
              input##focus;
              input##.selectionStart := s;
              input##.selectionEnd := e))

(** Renders the app based on updated info *)
let render_app () =
  match Dom_html.getElementById_opt "root" with
  | None -> ()
  | Some root ->
      let saved_focus = capture_name_focus () in
      while Js.Opt.test root##.firstChild do
        Js.Opt.iter root##.firstChild (fun child -> Dom.removeChild root child)
      done;
      let body =
        match (state.phase, state.snapshot) with
        | Lobby, _ | _, None -> render_lobby ()
        | _, Some snap -> render_table snap
      in
      let trump_for_modal =
        match state.snapshot with
        | Some snap -> suit_of_comms snap.trump
        | None -> Card.Spades
      in
      let modals =
        [
          render_rules_modal ();
          render_last_trick_modal trump_for_modal;
          render_confirm_exit_modal ();
        ]
        |> List.filter_map Fun.id
      in
      let main_shell =
        el "main" ~cls:"app-shell" ([ render_topbar (); body ] @ modals)
      in
      Dom.appendChild root main_shell;
      restore_name_focus saved_focus

let () = render_ref := render_app

let is_typing_in_input (ev : Dom_html.keyboardEvent Js.t) =
  Js.Opt.case ev##.target
    (fun () -> false)
    (fun target ->
      let tag = String.uppercase_ascii (Js.to_string target##.tagName) in
      tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT")

(** set up keyboard shortcuts *)
let lobby_keyboard_shortcuts () =
  Dom_html.window##.onkeydown
  := Dom_html.handler (fun ev ->
      if is_typing_in_input ev then Js._true
      else
        let key = Js.Optdef.case ev##.key (fun () -> "") Js.to_string in
        match String.lowercase_ascii key with
        | "escape" ->
            if
              state.rules_open || state.last_trick_open
              || state.confirm_exit_open
            then begin
              state.rules_open <- false;
              state.last_trick_open <- false;
              state.confirm_exit_open <- false;
              render ()
            end;
            Js._true
        | "r" ->
            state.rules_open <- not state.rules_open;
            render ();
            Js._true
        | "l" ->
            if Option.is_some state.last_trick then begin
              state.last_trick_open <- not state.last_trick_open;
              render ()
            end;
            Js._true
        | _ -> Js._true)

(** entry point *)
let () =
  Random.self_init ();
  Lwt.async (fun () ->
      let* _ = Lwt_js_events.onload () in
      lobby_keyboard_shortcuts ();
      render ();
      Game_loop.start_lobby_watch ();
      Lwt.return_unit)
