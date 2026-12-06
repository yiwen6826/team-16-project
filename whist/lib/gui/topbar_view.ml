open Js_of_ocaml
open Dom_helpers
open App_state
open Whist

let render_topbar () =
  let center =
    match state.snapshot with
    | Some (snap : Comms.state_son) when state.phase <> Lobby ->
        let t0, t1 = (snap.Comms.team_0_score, snap.Comms.team_1_score) in
        let display_round =
          if snap.Comms.round_number >= 13 then 13
          else snap.Comms.round_number + 1
        in
        el "div" ~cls:"scoreboard"
          ~attrs:[ ("aria-label", "Team score across 13 rounds") ]
          [
            el "div" ~cls:"score-side"
              [
                el "div" ~cls:"score-side-text"
                  [
                    el "span" ~cls:"score-team-name" [ text "Keeton" ];
                    el "span" ~cls:"score-tricks-sub" [ text "Seats 1 & 3" ];
                  ];
                el "strong" ~cls:"score-points keeton tabular-nums"
                  [ text (string_of_int t0) ];
              ];
            el "div" ~cls:"score-center-meta tabular-nums"
              [
                el "span"
                  [ text (Printf.sprintf "Round %d of 13" display_round) ];
                el "span" [ text "Most points wins" ];
              ];
            el "div" ~cls:"score-side score-side-right"
              [
                el "strong" ~cls:"score-points becker tabular-nums"
                  [ text (string_of_int t1) ];
                el "div" ~cls:"score-side-text"
                  [
                    el "span" ~cls:"score-team-name" [ text "Becker" ];
                    el "span" ~cls:"score-tricks-sub" [ text "Seats 2 & 4" ];
                  ];
              ];
          ]
    | _ ->
        el "div" ~cls:"topbar-lobby-meta"
          [ el "span" [ text "13-Round Partnership Salon" ] ]
  in
  let rules_btn =
    make_button ~cls:"header-util-btn"
      ~attrs:[ ("aria-label", "Open Whist rules") ]
      ~on_click:(fun () ->
        state.rules_open <- true;
        render ())
      [ icon_book (); el "span" [ text "Rules" ] ]
  in
  let actions =
    [ (rules_btn :> Dom.node Js.t) ]
    (* NEW DEAL (disabled): needs a server restart message.
    @
    if state.phase <> Lobby then
      [
        (make_button ~cls:"new-deal-btn"
           ~on_click:(fun () -> start_new_deal ())
           [ text "New Deal" ]
          :> Dom.node Js.t);
      ]
    else [] *)
  in
  el "header" ~cls:"topbar"
    [
      el "div" ~cls:"brand-zone"
        [
          el "span" ~cls:"brand-crest"
            ~attrs:[ ("aria-hidden", "true") ]
            [ text "W" ];
          el "h1" ~cls:"brand-wordmark" [ text "Clarkson Whist" ];
        ];
      center;
      el "div" ~cls:"header-actions" actions;
    ]