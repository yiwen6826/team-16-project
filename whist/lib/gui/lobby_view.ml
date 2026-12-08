open Js_of_ocaml
open Whist
open Dom_helpers
open App_state
open Game_loop

let roster_item seat_num name role_label is_keeton =
  el "div" ~cls:"roster-pill"
    [
      el "span"
        ~cls:(if is_keeton then "text-keeton" else "text-becker")
        [
          text
            (Printf.sprintf "Seat %d · %s" seat_num
               (if is_keeton then "Keeton" else "Becker"));
        ];
      el "strong" [ text name ];
      el "span" [ text role_label ];
    ]

let render_roster () =
  el "div" ~cls:"lobby-roster-preview"
    (List.init 4 (fun i ->
         let is_keeton = i mod 2 = 0 in
         match List.nth_opt state.names i with
         | Some name when name <> "" ->
             roster_item (i + 1) name
               (if state.joined && i = state.my_pid then "You" else "Seated")
               is_keeton
         | _ -> roster_item (i + 1) "Waiting…" "Open seat" is_keeton))

(* Shared setting: the server keeps it, every seated player sees the current
   value in their lobby snapshot, and any of them can change it. *)
let render_bot_toggle () =
  let toggled =
    match state.snapshot with
    | Some s -> s.Comms.bot_mode
    | None -> 0
  in
  let option label selected value =
    (make_button
       ~cls:(if selected then "target-btn is-selected" else "target-btn")
       ~disabled:state.seat_request_pending
       ~on_click:(fun () -> set_bot_mode value)
       [ text label ]
      :> Dom.node Js.t)
  in
  el "div" ~cls:"lobby-field-group"
    [
      el "span" ~cls:"lobby-label"
        [ text "Bot Strategy (empty seats fill with bots after 2 minutes)" ];
      el "div" ~cls:"target-toggle-group"
        [
          option "Classic Bot" (if toggled = 0 then true else false) 0;
          option "Smart Bot" (if toggled = 1 then true else false) 1;
          option "Counting Bot" (if toggled = 2 then true else false) 2;
        ];
    ]

let render_lobby () =
  let form = Dom_html.createForm doc in
  form##.className := Js.string "lobby-card";
  form##.onsubmit :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        if not state.joined then join ();
        Js._false);
  let seats_taken = List.length (List.filter (( <> ) "") state.names) in
  let form_children =
    if state.joined then
      [
        render_roster ();
        render_bot_toggle ();
        el "p" ~cls:"muted-note"
          [
            text
              (Printf.sprintf
                 "Seated as Seat %d. Waiting for %d more player(s)…"
                 (state.my_pid + 1) (4 - seats_taken));
          ];
        el "div" ~cls:"lobby-actions"
          [
            (make_button ~cls:"btn-primary-gold"
               ~disabled:state.seat_request_pending ~on_click:start_game_now
               [ text "Start Game Now" ]
              :> Dom.node Js.t);
            (make_button ~cls:"btn-secondary-salon"
               ~disabled:state.seat_request_pending ~on_click:return_to_lobby
               [ text "Leave Game" ]
              :> Dom.node Js.t);
          ];
      ]
    else begin
      let name_input = Dom_html.createInput ~_type:(Js.string "text") doc in
      name_input##.id := Js.string "player-name-input";
      name_input##.className := Js.string "lobby-input";
      name_input##.maxLength := 22;
      name_input##.placeholder := Js.string "e.g. Duke Michael";
      name_input##.value := Js.string state.player_name;
      name_input##.oninput :=
        Dom_html.handler (fun _ ->
            state.player_name <- Js.to_string name_input##.value;
            Js._true);
      let submit_btn = Dom_html.createButton ~_type:(Js.string "submit") doc in
      submit_btn##.className := Js.string "btn-primary-gold w-full";
      submit_btn##.disabled := Js.bool state.seat_request_pending;
      Dom.appendChild submit_btn (text "Take Your Seat");
      [
        el "div" ~cls:"lobby-field-group"
          [
            el "label" ~cls:"lobby-label"
              ~attrs:[ ("for", "player-name-input") ]
              [ text "Your Table Name" ];
            (name_input :> Dom.node Js.t);
          ];
        render_roster ();
        el "p" ~cls:"muted-note"
          [
            text
              (match seats_taken with
              | 0 -> "No one has joined yet."
              | n -> Printf.sprintf "%d of 4 seats taken." n);
          ];
        (submit_btn :> Dom.node Js.t);
      ]
    end
  in
  List.iter (fun c -> Dom.appendChild form c) form_children;
  let shell_children =
    [
      el "div" ~cls:"lobby-intro"
        [
          el "p" ~cls:"lobby-kicker" [ text "Clarkson House" ];
          el "h2" ~cls:"lobby-heading"
            [ text "Take Your Seat at the Whist Table" ];
          el "p" ~cls:"lobby-subtitle"
            [
              text
                "Four players, two partnerships, thirteen rounds. Turns move \
                 counterclockwise (Seat 1 → 2 → 3 → 4), and the partnership \
                 with the most points wins.";
            ];
        ];
    ]
    @ (match state.error_banner with
      | Some msg ->
          [
            el "div" ~cls:"lobby-alert"
              ~attrs:[ ("role", "alert") ]
              [ text msg ];
          ]
      | None -> [])
    @ [ (form :> Dom.node Js.t) ]
  in
  el "section" ~cls:"game-room"
    [
      el "div" ~cls:"lobby-shell" shell_children;
      el "footer" ~cls:"salon-footer"
        [
          el "span" [ text "Clarkson House · Partnership Whist" ];
          el "span" ~cls:"salon-footer-crest"
            [ text "13 Rounds · Most Points Wins" ];
        ];
    ]
