open Js_of_ocaml
open Dom_helpers
open App_state
open Cards_view
open Game_loop

let render_rules_modal () =
  if not state.rules_open then None
  else
    let close () =
      state.rules_open <- false;
      render ()
    in
    let backdrop = doc##createElement (Js.string "div") in
    backdrop##.className := Js.string "modal-backdrop";
    backdrop##setAttribute (Js.string "role") (Js.string "dialog");
    backdrop##setAttribute (Js.string "aria-modal") (Js.string "true");
    backdrop##setAttribute
      (Js.string "aria-labelledby")
      (Js.string "rules-modal-title");
    backdrop##.onclick :=
      Dom_html.handler (fun _ ->
          close ();
          Js._true);

    let panel = doc##createElement (Js.string "div") in
    panel##.className := Js.string "modal-panel";
    panel##.onclick :=
      Dom_html.handler (fun ev ->
          Dom_html.stopPropagation ev;
          Js._true);

    let close_btn =
      make_button ~cls:"modal-close"
        ~attrs:[ ("aria-label", "Close rules") ]
        ~on_click:close
        [ icon_close () ]
    in
    let header =
      el "div" ~cls:"modal-header"
        [
          el "div"
            [
              el "p" ~cls:"modal-kicker" [ text "Standard Whist Rules" ];
              el "h2"
                ~attrs:[ ("id", "rules-modal-title") ]
                [ text "How Partnership Whist Is Played" ];
            ];
          (close_btn :> Dom.node Js.t);
        ]
    in
    let rule_block title parts =
      el "div" ~cls:"rule-block" [ el "h3" [ text title ]; el "p" parts ]
    in
    let body =
      el "div" ~cls:"modal-body"
        [
          el "div" ~cls:"rule-grid"
            [
              rule_block "Partnerships & Turn Order"
                [
                  text "Seats 1 & 3 form ";
                  el "strong" [ text "Keeton" ];
                  text " and Seats 2 & 4 form ";
                  el "strong" [ text "Becker" ];
                  text ", seated across from each other. Turns proceed ";
                  el "strong" [ text "counterclockwise" ];
                  text
                    " around the table (bottom → right → top → left; Seat 1 → \
                     2 → 3 → 4).";
                ];
              rule_block "Following Suit & Trumps"
                [
                  text "The first card played sets the ";
                  el "strong" [ text "round suit" ];
                  text
                    ", and players must follow the round suit if able. Any \
                     trump beats cards of the round suit; otherwise the \
                     highest card of the round suit wins the round and opens \
                     the next.";
                ];
              rule_block "13 Rounds & Scoring"
                [
                  text "A full game consists of all ";
                  el "strong" [ text "13 rounds" ];
                  text ". Each round won awards ";
                  el "strong" [ text "1 point" ];
                  text
                    " to that partnership; after 13 rounds, the team with the \
                     most points wins.";
                ];
              rule_block "Keyboard Controls"
                [
                  text "Use ";
                  el "kbd" [ text "←" ];
                  text " / ";
                  el "kbd" [ text "→" ];
                  text " to step through your hand and ";
                  el "kbd" [ text "Enter" ];
                  text " to play. Press ";
                  el "kbd" [ text "L" ];
                  text " to inspect the last round or ";
                  el "kbd" [ text "R" ];
                  text " for rules.";
                ];
            ];
          el "div" ~cls:"modal-footer-bar"
            [
              el "span" ~cls:"modal-footer-note"
                [ text "13 rounds · Most points wins" ];
              (make_button ~cls:"btn-primary-gold" ~on_click:close
                 [ text "Return to Table" ]
                :> Dom.node Js.t);
            ];
        ]
    in
    Dom.appendChild panel header;
    Dom.appendChild panel body;
    Dom.appendChild backdrop panel;
    Some (backdrop :> Dom.node Js.t)

let render_last_trick_modal trump_suit =
  match (state.last_trick_open, state.last_trick) with
  | true, Some trick ->
      let close () =
        state.last_trick_open <- false;
        render ()
      in
      let backdrop = doc##createElement (Js.string "div") in
      backdrop##.className := Js.string "modal-backdrop";
      backdrop##setAttribute (Js.string "role") (Js.string "dialog");
      backdrop##setAttribute (Js.string "aria-modal") (Js.string "true");
      backdrop##setAttribute
        (Js.string "aria-labelledby")
        (Js.string "last-trick-title");
      backdrop##.onclick :=
        Dom_html.handler (fun _ ->
            close ();
            Js._true);

      let panel = doc##createElement (Js.string "div") in
      panel##.className := Js.string "modal-panel modal-panel-sm";
      panel##.onclick :=
        Dom_html.handler (fun ev ->
            Dom_html.stopPropagation ev;
            Js._true);

      let close_btn =
        make_button ~cls:"modal-close"
          ~attrs:[ ("aria-label", "Close last round") ]
          ~on_click:close
          [ icon_close () ]
      in
      let header =
        el "div" ~cls:"modal-header"
          [
            el "div"
              [
                el "p" ~cls:"modal-kicker"
                  [
                    text
                      (Printf.sprintf "Round %d · Round Suit: %s %s"
                         trick.trick_number
                         (Whist.Card.suit_symbol trick.round_suit)
                         (Whist.Card.suit_name trick.round_suit));
                  ];
                el "h2"
                  ~attrs:[ ("id", "last-trick-title") ]
                  [
                    text
                      (Printf.sprintf "Won by %s (%s)"
                         (seat_display_name trick.winner_uid)
                         (team_name trick.winning_team));
                  ];
              ];
            (close_btn :> Dom.node Js.t);
          ]
      in
      let compass_slots =
        List.map
          (fun rel ->
            let uid = uid_for_rel_seat state.my_pid rel in
            let play_opt = List.assoc_opt uid trick.plays in
            let is_winner = uid = trick.winner_uid in
            let label =
              let base =
                if uid = state.my_pid then seat_display_name uid ^ " (You)"
                else seat_display_name uid
              in
              if is_winner then base ^ " · Winner" else base
            in
            let children =
              [
                el "span"
                  ~cls:
                    (if is_winner then "compass-label is-winner"
                     else "compass-label")
                  [ text label ];
              ]
              @
              match play_opt with
              | Some card ->
                  [
                    render_static_card card ~is_trump:(card.suit = trump_suit)
                      ~compact:true ~winning:is_winner;
                  ]
              | None -> []
            in
            el "div"
              ~cls:
                (Printf.sprintf "compass-slot compass-%s" (rel_seat_class rel))
              children)
          [ North; West; East; South ]
      in
      let compass = el "div" ~cls:"last-trick-compass" compass_slots in
      Dom.appendChild panel header;
      Dom.appendChild panel compass;
      Dom.appendChild backdrop panel;
      Some (backdrop :> Dom.node Js.t)
  | _ -> None

let render_confirm_exit_modal () =
  if not state.confirm_exit_open then None
  else
    let close () =
      state.confirm_exit_open <- false;
      render ()
    in
    let backdrop = doc##createElement (Js.string "div") in
    backdrop##.className := Js.string "modal-backdrop";
    backdrop##setAttribute (Js.string "role") (Js.string "dialog");
    backdrop##setAttribute (Js.string "aria-modal") (Js.string "true");
    backdrop##setAttribute
      (Js.string "aria-labelledby")
      (Js.string "exit-modal-title");
    backdrop##.onclick :=
      Dom_html.handler (fun _ ->
          close ();
          Js._true);

    let panel = doc##createElement (Js.string "div") in
    panel##.className := Js.string "modal-panel";
    panel##.onclick :=
      Dom_html.handler (fun ev ->
          Dom_html.stopPropagation ev;
          Js._true);

    let close_btn =
      make_button ~cls:"modal-close"
        ~attrs:[ ("aria-label", "Close Exit") ]
        ~on_click:close
        [ icon_close () ]
    in
    let header =
      el "div" ~cls:"modal-header"
        [
          el "div"
            [
              el "p" ~cls:"modal-kicker"
                ~attrs:[ ("id", "exit-modal-title") ]
                [
                  text
                    "Are you sure you want to\n                 leave the game?";
                ];
              el "p" ~cls:"modal-kicker"
                [
                  text
                    "You will\n\
                    \                 be replaced by a classic bot who \
                     inherits your  hand.";
                ];
            ];
          (close_btn :> Dom.node Js.t);
        ]
    in
    let body =
      el "div" ~cls:"modal-body"
        [
          (make_button ~cls:"btn-primary-gold" ~on_click:close
             [ text "Return to Table" ]
            :> Dom.node Js.t);
          (make_button ~cls:"btn-primary-gold"
             ~on_click:(fun () ->
               close ();
               return_to_lobby ())
             [ text "Leave Game" ]
            :> Dom.node Js.t);
        ]
    in
    Dom.appendChild panel header;
    Dom.appendChild panel body;
    Dom.appendChild backdrop panel;
    Some (backdrop :> Dom.node Js.t)
