open Js_of_ocaml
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
         | Some name ->
             roster_item (i + 1) name
               (if state.joined && i = state.my_pid then "You" else "Seated")
               is_keeton
         | None -> roster_item (i + 1) "Waiting…" "Open seat" is_keeton))

let render_lobby () =
  let form = Dom_html.createForm doc in
  form##.className := Js.string "lobby-card";
  form##.onsubmit :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        if not state.joined then join ();
        Js._false);
  let form_children =
    if state.joined then
      [
        render_roster ();
        el "p" ~cls:"muted-note"
          [
            text
              (Printf.sprintf
                 "Seated as Seat %d. Waiting for %d more player(s)…"
                 (state.my_pid + 1)
                 (4 - List.length state.names));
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
