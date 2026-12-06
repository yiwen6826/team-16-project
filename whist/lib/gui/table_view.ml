open Js_of_ocaml
open Dom_helpers
open App_state
open Game_loop
open Cards_view
open Whist

let render_table (snap : Comms.state_son) =
  hand_button_slots := [];
  let me = state.my_pid in
  let trump = suit_of_comms snap.trump in
  let current_suit = Option.map suit_of_comms snap.current_suit in
  let t0, t1 = (snap.team_0_score, snap.team_1_score) in
  let completed_rounds = t0 + t1 in
  let display_round =
    if snap.round_number >= 13 then 13 else snap.round_number + 1
  in
  let is_my_turn = state.phase = Playing && snap.current_player = me in
  let sorted_hand = sort_hand (hand_of snap) in
  let legal_count =
    List.fold_left
      (fun acc card -> if is_card_legal snap card then acc + 1 else acc)
      0 sorted_hand
  in

  let round_suit_node =
    match current_suit with
    | None -> el "strong" [ text "Not set yet" ]
    | Some s ->
        el "strong"
          ~cls:(if is_red_suit s then "suit-inline-red" else "suit-inline-dark")
          [ text (Printf.sprintf "%s %s" (suit_symbol s) (suit_name s)) ]
  in

  let lobby_btn =
    make_button ~cls:"status-inline-action"
      ~on_click:(fun () ->
        state.confirm_exit_open <- true;
        render ())
      [ icon_logout (); el "span" [ text "Lobby" ] ]
  in

  let status_strip =
    el "div" ~cls:"status-strip"
      ~attrs:[ ("aria-live", "polite") ]
      [
        el "span" ~cls:"status-turn-primary" [ text state.status_message ];
        el "span" ~cls:"status-sep"
          ~attrs:[ ("aria-hidden", "true") ]
          [ text "·" ];
        el "span" ~cls:"tabular-nums"
          [ text (Printf.sprintf "Round %d of 13" display_round) ];
        el "span" ~cls:"status-sep"
          ~attrs:[ ("aria-hidden", "true") ]
          [ text "·" ];
        el "span" [ text "Round Suit: "; round_suit_node ];
        (* SEED (disabled): the seed now belongs to the server. *)
        (lobby_btn :> Dom.node Js.t);
      ]
  in

  let plaques =
    List.init 4 (fun uid ->
        render_player_plaque ~uid ~rel_seat:(rel_seat_for me uid)
          ~card_count:(List.nth snap.hand_sizes uid)
          ~active:(state.phase = Playing && snap.current_player = uid))
  in

  let opponent_fans =
    List.map
      (fun rel ->
        let uid = uid_for_rel_seat me rel in
        let count = List.nth snap.hand_sizes uid in
        let back_size = if rel = North then "sm" else "xs" in
        el "div"
          ~cls:
            (Printf.sprintf "opponent-fan opponent-fan-%s" (rel_seat_class rel))
          ~attrs:
            [
              ( "aria-label",
                Printf.sprintf "%s holds %d cards" (seat_display_name uid) count
              );
            ]
          (List.init count (fun _ -> render_card_back ~size:back_size)))
      [ North; West; East ]
  in

  let trump_badge =
    el "div" ~cls:"trump-badge"
      ~attrs:[ ("aria-label", "Trump suit is " ^ suit_name trump) ]
      [
        el "span"
          ~cls:
            (Printf.sprintf "trump-suit-glyph %s"
               (if is_red_suit trump then "is-red" else "is-black"))
          ~attrs:[ ("aria-hidden", "true") ]
          [ text (suit_symbol trump) ];
        el "div" ~cls:"trump-copy"
          [
            el "span" ~cls:"trump-kicker" [ text "Trump Suit" ];
            el "span" ~cls:"trump-value" [ text (suit_name trump) ];
          ];
      ]
  in

  let pile_btn =
    make_button ~cls:"tricks-pile-btn"
      ~disabled:(Option.is_none state.last_trick)
      ~attrs:
        [
          ( "aria-label",
            match state.last_trick with
            | Some _ ->
                Printf.sprintf "View last round (%d rounds completed)"
                  completed_rounds
            | None -> "No completed rounds yet" );
        ]
      ~on_click:(fun () ->
        if Option.is_some state.last_trick then begin
          state.last_trick_open <- true;
          render ()
        end)
      [
        el "div" ~cls:"pile-mini-stack"
          ~attrs:[ ("aria-hidden", "true") ]
          [ render_card_back ~size:"xs"; render_card_back ~size:"xs" ];
        el "div" ~cls:"pile-copy"
          [
            el "span" ~cls:"pile-count tabular-nums"
              [
                text
                  (Printf.sprintf "%d %s" completed_rounds
                     (if completed_rounds = 1 then "round" else "rounds"));
              ];
            el "span" ~cls:"pile-sub"
              [
                text
                  (if Option.is_some state.last_trick then "Inspect last round"
                   else "13 total rounds");
              ];
          ];
      ]
  in

  let collect_cls =
    match state.phase with
    | Trick_complete winner_uid ->
        " collect-" ^ rel_seat_class (rel_seat_for me winner_uid)
    | _ -> ""
  in

  let trick_cards =
    List.init 4 (fun uid ->
        match table_at snap uid with
        | None -> None
        | Some card ->
            let rel = rel_seat_for me uid in
            let is_winning =
              match state.phase with
              | Trick_complete w -> w = uid
              | _ -> false
            in
            Some
              (el "div"
                 ~cls:
                   (Printf.sprintf "trick-card-slot trick-slot-%s"
                      (rel_seat_class rel))
                 [
                   render_static_card card ~is_trump:(card.suit = trump)
                     ~compact:true ~winning:is_winning;
                 ]))
    |> List.filter_map Fun.id
  in

  let trick_empty_cue =
    if trick_cards = [] && state.phase = Playing then
      [
        el "div" ~cls:"trick-empty-cue"
          [
            text
              (if is_my_turn then "Your turn to open — select a card below"
               else
                 Printf.sprintf "Awaiting %s to open"
                   (seat_display_name snap.current_player));
          ];
      ]
    else []
  in

  let trick_arena =
    el "div" ~cls:("trick-arena" ^ collect_cls) (trick_cards @ trick_empty_cue)
  in

  let summary_overlay =
    if state.phase <> Game_complete then []
    else
      let winning_team = if t0 > t1 then 0 else 1 in
      [
        el "div" ~cls:"summary-overlay"
          ~attrs:[ ("role", "region"); ("aria-live", "polite") ]
          [
            el "div" ~cls:"summary-card"
              [
                el "p" ~cls:"summary-kicker" [ text "All 13 Rounds Complete" ];
                el "h2" ~cls:"summary-title"
                  [
                    text
                      (Printf.sprintf "%s Wins %d–%d" (team_name winning_team)
                         (max t0 t1) (min t0 t1));
                  ];
                el "p" ~cls:"muted-note"
                  [
                    text "Final score across 13 rounds (1 point per round won).";
                  ];
                el "div" ~cls:"summary-stats"
                  [
                    el "div" ~cls:"summary-stat-team"
                      [
                        el "span" ~cls:"text-keeton" [ text "Keeton" ];
                        el "strong" ~cls:"tabular-nums"
                          [ text (Printf.sprintf "%d pts" t0) ];
                      ];
                    el "div" ~cls:"summary-stat-team"
                      [
                        el "span" ~cls:"text-becker" [ text "Becker" ];
                        el "strong" ~cls:"tabular-nums"
                          [ text (Printf.sprintf "%d pts" t1) ];
                      ];
                  ];
                (* PLAY AGAIN (disabled): needs a server restart message.
                   (make_button ~cls:"btn-primary-gold w-full" ~on_click:(fun ()
                   -> start_new_deal ()) [ text "Play Again" ] :> Dom.node
                   Js.t); *)
              ];
          ];
      ]
  in

  let table_surface =
    el "div" ~cls:"table-surface"
      ([ el "div" ~cls:"felt-inlay" ~attrs:[ ("aria-hidden", "true") ] [] ]
      @ plaques @ opponent_fans
      @ [ trump_badge; (pile_btn :> Dom.node Js.t); trick_arena ]
      @ summary_overlay)
  in

  let hand_len = List.length sorted_hand in
  let hand_rule_hint =
    match (is_my_turn, current_suit) with
    | true, Some s ->
        [
          el "span" ~attrs:[ ("aria-hidden", "true") ] [ text "·" ];
          el "span"
            [
              text
                (if legal_count = hand_len then "Any card is legal"
                 else "Must follow " ^ String.lowercase_ascii (suit_name s));
            ];
        ]
    | _ -> []
  in

  let hand_card_slots =
    List.mapi
      (fun idx card ->
        let disabled = (not is_my_turn) || not (is_card_legal snap card) in
        let btn =
          render_interactive_card card ~is_trump:(card.suit = trump) ~disabled
        in
        hand_button_slots := !hand_button_slots @ [ btn ];
        let slot = doc##createElement (Js.string "div") in
        slot##.className := Js.string "hand-card-slot";
        slot##.onkeydown :=
          Dom_html.handler (fun ev ->
              let key = Js.Optdef.case ev##.key (fun () -> "") Js.to_string in
              if key = "ArrowLeft" || key = "ArrowRight" then begin
                Dom.preventDefault ev;
                let buttons = !hand_button_slots in
                let len = List.length buttons in
                if len > 0 then
                  let dir = if key = "ArrowRight" then 1 else -1 in
                  let next_idx = (idx + dir + len) mod len in
                  match List.nth_opt buttons next_idx with
                  | Some next_btn -> next_btn##focus
                  | None -> ()
              end;
              Js._true);
        Dom.appendChild slot btn;
        (slot :> Dom.node Js.t))
      sorted_hand
  in

  let hand_dock =
    el "div" ~cls:"hand-dock"
      [
        el "div" ~cls:"hand-dock-meta"
          ([
             el "strong" [ text "Your Hand" ];
             el "span" ~attrs:[ ("aria-hidden", "true") ] [ text "·" ];
             el "span" ~cls:"tabular-nums"
               [
                 text
                   (Printf.sprintf "%d %s" hand_len
                      (if hand_len = 1 then "card" else "cards"));
               ];
           ]
          @ hand_rule_hint);
        el "div" ~cls:"hand-row"
          ~attrs:[ ("role", "group"); ("aria-label", "Your playing cards") ]
          hand_card_slots;
      ]
  in

  (* BOTS (disabled) let bot_label = match state.bot_mode with | Smart_bot ->
     "Smart Bot" | Classic_bot -> "Classic Bot" in *)
  let section_children =
    [ status_strip ]
    @ (match state.error_banner with
      | Some msg ->
          [
            el "div" ~cls:"table-error-toast"
              ~attrs:[ ("role", "alert") ]
              [ text msg ];
          ]
      | None -> [])
    @ [
        el "div" ~cls:"table-stage"
          [
            el "div" ~cls:"table-shadow" ~attrs:[ ("aria-hidden", "true") ] [];
            table_surface;
          ];
        hand_dock;
        el "footer" ~cls:"salon-footer"
          [
            el "span" [ text "Clarkson House · Partnership Whist" ];
            el "span" ~cls:"salon-footer-crest" [ text "13 Rounds" ];
            el "span" [ text "Press R for Rules · L for Last Round" ];
          ];
      ]
  in
  el "section" ~cls:"game-room" section_children

(* open Js_of_ocaml open Dom_helpers open App_state open Game_loop open
   Cards_view open Whist

   let render_table st = hand_button_slots := []; let p0 =
   Model.get_player_by_id st 0 in let info = Model.get_player_view st p0 in let
   t0, t1 = Model.get_team_scores st in let completed_rounds = t0 + t1 in let
   display_round = if info.pi_round_number >= 13 then 13 else
   info.pi_round_number + 1 in let is_my_turn = state.phase = Playing &&
   info.pi_current_player = 0 in let sorted_hand = sort_hand
   info.pi_current_cards in let legal_count = List.fold_left (fun acc card -> if
   is_card_legal st p0 card then acc + 1 else acc) 0 sorted_hand in

   let round_suit_node = match info.pi_current_suit with | None -> el "strong" [
   text "Not set yet" ] | Some s -> el "strong" ~cls:(if is_red_suit s then
   "suit-inline-red" else "suit-inline-dark") [ text (Printf.sprintf "%s %s"
   (suit_symbol s) (suit_name s)) ] in

   let lobby_btn = make_button ~cls:"status-inline-action"
   ~on_click:return_to_lobby [ icon_logout (); el "span" [ text "Lobby" ] ] in

   let status_strip = el "div" ~cls:"status-strip" ~attrs:[ ("aria-live",
   "polite") ] [ el "span" ~cls:"status-turn-primary" [ text
   state.status_message ]; el "span" ~cls:"status-sep" ~attrs:[ ("aria-hidden",
   "true") ] [ text "·" ]; el "span" ~cls:"tabular-nums" [ text (Printf.sprintf
   "Round %d of 13" display_round) ]; el "span" ~cls:"status-sep" ~attrs:[
   ("aria-hidden", "true") ] [ text "·" ]; el "span" [ text "Round Suit: ";
   round_suit_node ]; el "span" ~cls:"status-sep" ~attrs:[ ("aria-hidden",
   "true") ] [ text "·" ]; el "span" ~cls:"tabular-nums" [ text (Printf.sprintf
   "Seed #%d" state.active_seed) ]; (lobby_btn :> Dom.node Js.t); ] in

   let plaques = List.init 4 (fun uid -> let view = Model.get_player_view st
   (Model.get_player_by_id st uid) in render_player_plaque ~uid
   ~rel_seat:(rel_seat_for 0 uid) ~card_count:(List.length
   view.pi_current_cards) ~active:(state.phase = Playing &&
   info.pi_current_player = uid)) in

   let opponent_fans = List.map (fun rel -> let uid = uid_for_rel_seat 0 rel in
   let view = Model.get_player_view st (Model.get_player_by_id st uid) in let
   count = List.length view.pi_current_cards in let back_size = if rel = North
   then "sm" else "xs" in el "div" ~cls: (Printf.sprintf "opponent-fan
   opponent-fan-%s" (rel_seat_class rel)) ~attrs: [ ( "aria-label",
   Printf.sprintf "%s holds %d cards" (seat_display_name uid) count ); ]
   (List.init count (fun _ -> render_card_back ~size:back_size))) [ North; West;
   East ] in

   let trump_badge = el "div" ~cls:"trump-badge" ~attrs:[ ("aria-label", "Trump
   suit is " ^ suit_name info.pi_trump) ] [ el "span" ~cls: (Printf.sprintf
   "trump-suit-glyph %s" (if is_red_suit info.pi_trump then "is-red" else
   "is-black")) ~attrs:[ ("aria-hidden", "true") ] [ text (suit_symbol
   info.pi_trump) ]; el "div" ~cls:"trump-copy" [ el "span" ~cls:"trump-kicker"
   [ text "Trump Suit" ]; el "span" ~cls:"trump-value" [ text (suit_name
   info.pi_trump) ]; ]; ] in

   let pile_btn = make_button ~cls:"tricks-pile-btn" ~disabled:(Option.is_none
   state.last_trick) ~attrs: [ ( "aria-label", match state.last_trick with |
   Some _ -> Printf.sprintf "View last round (%d rounds completed)"
   completed_rounds | None -> "No completed rounds yet" ); ] ~on_click:(fun ()
   -> if Option.is_some state.last_trick then begin state.last_trick_open <-
   true; render () end) [ el "div" ~cls:"pile-mini-stack" ~attrs:[
   ("aria-hidden", "true") ] [ render_card_back ~size:"xs"; render_card_back
   ~size:"xs" ]; el "div" ~cls:"pile-copy" [ el "span" ~cls:"pile-count
   tabular-nums" [ text (Printf.sprintf "%d %s" completed_rounds (if
   completed_rounds = 1 then "round" else "rounds")); ]; el "span"
   ~cls:"pile-sub" [ text (if Option.is_some state.last_trick then "Inspect last
   round" else "13 total rounds"); ]; ]; ] in

   let collect_cls = match state.phase with | Trick_complete winner_uid -> "
   collect-" ^ rel_seat_class (rel_seat_for 0 winner_uid) | _ -> "" in

   let trick_cards = List.init 4 (fun uid -> match info.pi_table.(uid) with |
   None -> None | Some card -> let rel = rel_seat_for 0 uid in let is_winning =
   match state.phase with | Trick_complete w -> w = uid | _ -> false in Some (el
   "div" ~cls: (Printf.sprintf "trick-card-slot trick-slot-%s" (rel_seat_class
   rel)) [ render_static_card card ~is_trump:(card.suit = info.pi_trump)
   ~compact:true ~winning:is_winning; ])) |> List.filter_map Fun.id in

   let trick_empty_cue = if trick_cards = [] && state.phase = Playing then [ el
   "div" ~cls:"trick-empty-cue" [ text (if is_my_turn then "Your turn to open —
   select a card below" else Printf.sprintf "Awaiting %s to open"
   (seat_display_name info.pi_current_player)); ]; ] else [] in

   let trick_arena = el "div" ~cls:("trick-arena" ^ collect_cls) (trick_cards @
   trick_empty_cue) in

   let summary_overlay = if state.phase <> Game_complete then [] else let
   winning_team = if t0 > t1 then 0 else 1 in [ el "div" ~cls:"summary-overlay"
   ~attrs:[ ("role", "region"); ("aria-live", "polite") ] [ el "div"
   ~cls:"summary-card" [ el "p" ~cls:"summary-kicker" [ text "All 13 Rounds
   Complete" ]; el "h2" ~cls:"summary-title" [ text (Printf.sprintf "%s Wins
   %d–%d" (team_name winning_team) (max t0 t1) (min t0 t1)); ]; el "p"
   ~cls:"muted-note" [ text "Final score across 13 rounds (1 point per round
   won)."; ]; el "div" ~cls:"summary-stats" [ el "div" ~cls:"summary-stat-team"
   [ el "span" ~cls:"text-keeton" [ text "Keeton" ]; el "strong"
   ~cls:"tabular-nums" [ text (Printf.sprintf "%d pts" t0) ]; ]; el "div"
   ~cls:"summary-stat-team" [ el "span" ~cls:"text-becker" [ text "Becker" ]; el
   "strong" ~cls:"tabular-nums" [ text (Printf.sprintf "%d pts" t1) ]; ]; ];
   (make_button ~cls:"btn-primary-gold w-full" ~on_click:(fun () ->
   start_new_deal ()) [ text "Play Again" ] :> Dom.node Js.t); ]; ]; ] in

   let table_surface = el "div" ~cls:"table-surface" ([ el "div"
   ~cls:"felt-inlay" ~attrs:[ ("aria-hidden", "true") ] [] ] @ plaques @
   opponent_fans @ [ trump_badge; (pile_btn :> Dom.node Js.t); trick_arena ] @
   summary_overlay) in

   let hand_len = List.length sorted_hand in let hand_rule_hint = match
   (is_my_turn, info.pi_current_suit) with | true, Some s -> [ el "span"
   ~attrs:[ ("aria-hidden", "true") ] [ text "·" ]; el "span" [ text (if
   legal_count = hand_len then "Any card is legal" else "Must follow " ^
   String.lowercase_ascii (suit_name s)); ]; ] | _ -> [] in

   let hand_card_slots = List.mapi (fun idx card -> let disabled = (not
   is_my_turn) || not (is_card_legal st p0 card) in let btn =
   render_interactive_card card ~is_trump:(card.suit = info.pi_trump) ~disabled
   in hand_button_slots := !hand_button_slots @ [ btn ]; let slot =
   doc##createElement (Js.string "div") in slot##.className := Js.string
   "hand-card-slot"; slot##.onkeydown := Dom_html.handler (fun ev -> let key =
   Js.Optdef.case ev##.key (fun () -> "") Js.to_string in if key = "ArrowLeft"
   || key = "ArrowRight" then begin Dom.preventDefault ev; let buttons =
   !hand_button_slots in let len = List.length buttons in if len > 0 then let
   dir = if key = "ArrowRight" then 1 else -1 in let next_idx = (idx + dir +
   len) mod len in match List.nth_opt buttons next_idx with | Some next_btn ->
   next_btn##focus | None -> () end; Js._true); Dom.appendChild slot btn; (slot
   :> Dom.node Js.t)) sorted_hand in

   let hand_dock = el "div" ~cls:"hand-dock" [ el "div" ~cls:"hand-dock-meta" ([
   el "strong" [ text "Your Hand" ]; el "span" ~attrs:[ ("aria-hidden", "true")
   ] [ text "·" ]; el "span" ~cls:"tabular-nums" [ text (Printf.sprintf "%d %s"
   hand_len (if hand_len = 1 then "card" else "cards")); ]; ] @ hand_rule_hint);
   el "div" ~cls:"hand-row" ~attrs:[ ("role", "group"); ("aria-label", "Your
   playing cards") ] hand_card_slots; ] in

   let bot_label = match state.bot_mode with | Smart_bot -> "Smart Bot" |
   Classic_bot -> "Classic Bot" in

   let section_children = [ status_strip ] @ (match state.error_banner with |
   Some msg -> [ el "div" ~cls:"table-error-toast" ~attrs:[ ("role", "alert") ]
   [ text msg ]; ] | None -> []) @ [ el "div" ~cls:"table-stage" [ el "div"
   ~cls:"table-shadow" ~attrs:[ ("aria-hidden", "true") ] []; table_surface; ];
   hand_dock; el "footer" ~cls:"salon-footer" [ el "span" [ text "Clarkson House
   · Partnership Whist" ]; el "span" ~cls:"salon-footer-crest" [ text bot_label
   ]; el "span" [ text "Press R for Rules · L for Last Round" ]; ]; ] in el
   "section" ~cls:"game-room" section_children *)
