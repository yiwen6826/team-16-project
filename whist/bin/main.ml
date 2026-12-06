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

let render_app () =
  match Dom_html.getElementById_opt "root" with
  | None -> ()
  | Some root ->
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
        [ render_rules_modal (); render_last_trick_modal trump_for_modal ]
        |> List.filter_map Fun.id
      in
      let main_shell =
        el "main" ~cls:"app-shell" ([ render_topbar (); body ] @ modals)
      in
      Dom.appendChild root main_shell

let () = render_ref := render_app

let is_typing_in_input (ev : Dom_html.keyboardEvent Js.t) =
  Js.Opt.case ev##.target
    (fun () -> false)
    (fun target ->
      let tag = String.uppercase_ascii (Js.to_string target##.tagName) in
      tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT")

let lobby_keyboard_shortcuts () =
  Dom_html.window##.onkeydown
  := Dom_html.handler (fun ev ->
      if is_typing_in_input ev then Js._true
      else
        let key = Js.Optdef.case ev##.key (fun () -> "") Js.to_string in
        match String.lowercase_ascii key with
        | "escape" ->
            if state.rules_open || state.last_trick_open then begin
              state.rules_open <- false;
              state.last_trick_open <- false;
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

let () =
  Random.self_init ();
  Lwt.async (fun () ->
      let* _ = Lwt_js_events.onload () in
      lobby_keyboard_shortcuts ();
      render ();
      Lwt.return_unit)


(* open Js_of_ocaml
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

let render_app () =
  match Dom_html.getElementById_opt "root" with
  | None -> ()
  | Some root ->
      while Js.Opt.test root##.firstChild do
        Js.Opt.iter root##.firstChild (fun child -> Dom.removeChild root child)
      done;
      let body =
        match (state.phase, state.model) with
        | Lobby, _ | _, None -> render_lobby ()
        | _, Some st -> render_table st
      in
      let trump_for_modal =
        match state.model with
        | Some st ->
            (Model.get_player_view st (Model.get_player_by_id st 0)).pi_trump
        | None -> Card.Spades
      in
      let modals =
        [ render_rules_modal (); render_last_trick_modal trump_for_modal ]
        |> List.filter_map Fun.id
      in
      let main_shell =
        el "main" ~cls:"app-shell" ([ render_topbar (); body ] @ modals)
      in
      Dom.appendChild root main_shell

let () = render_ref := render_app

let is_typing_in_input (ev : Dom_html.keyboardEvent Js.t) =
  Js.Opt.case ev##.target
    (fun () -> false)
    (fun target ->
      let tag = String.uppercase_ascii (Js.to_string target##.tagName) in
      tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT")

let lobby_keyboard_shortcuts () =
  Dom_html.window##.onkeydown
  := Dom_html.handler (fun ev ->
      if is_typing_in_input ev then Js._true
      else
        let key = Js.Optdef.case ev##.key (fun () -> "") Js.to_string in
        match String.lowercase_ascii key with
        | "escape" ->
            if state.rules_open || state.last_trick_open then begin
              state.rules_open <- false;
              state.last_trick_open <- false;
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

let () =
  Random.self_init ();
  Lwt.async (fun () ->
      let* _ = Lwt_js_events.onload () in
      lobby_keyboard_shortcuts ();
      render ();
      Lwt.return_unit) *)

(** [get_seed ()] prompts the user for an integer and returns it. If the user
    enters a non-integer, the function prints a message and prompts again. *)
(* let rec get_seed () =
  print_endline "Enter a seed to shuffle the cards: ";
  try int_of_string (String.trim (read_line ()))
  with Failure _ ->
    print_endline "Please enter a valid integer.";
    get_seed ()

(** [main ()] initializes and runs the game. *)
let main () =
  print_endline
    "Welcome to Whist! The year is 1820 and you and your partner must play \
     your cards right to stay afloat...";

  match Sys.argv.(1) with 
  | "client" -> Whist.Run_client.run Sys.argv.(2) Sys.argv.(3)
  | "server" -> Whist.Run_server.run (int_of_string Sys.argv.(2))
  | _ -> print_endline "sorry, please choose client or server"



  (* let seed = get_seed () in *)

  (* Controller.run seed *)

let () = main () *)
