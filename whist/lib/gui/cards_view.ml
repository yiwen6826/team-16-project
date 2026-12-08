open Whist
open Dom_helpers
open App_state
open Game_loop

let render_card_back ~size =
  el "div"
    ~cls:(Printf.sprintf "card-back-tile card-back-%s" size)
    ~attrs:[ ("aria-hidden", "true") ]
    [ el "span" [ text "W" ] ]

let card_inner_content (card : Card.card) ~compact =
  let symbol = Card.suit_symbol card.suit in
  let rank_str = Card.string_of_rank card.rank in
  let rank_cls = if card.rank = Card.Number 10 then "rank-ten" else "" in
  let is_court =
    match card.rank with
    | Card.Jack | Card.Queen | Card.King | Card.Ace -> true
    | Card.Number _ -> false
  in
  let center =
    match (is_court, compact) with
    | true, false ->
        el "span" ~cls:"card-center"
          ~attrs:[ ("aria-hidden", "true") ]
          [
            el "span" ~cls:"card-court-frame"
              [ el "span" ~cls:"card-court-suit" [ text symbol ] ];
          ]
    | _ ->
        el "span" ~cls:"card-center"
          ~attrs:[ ("aria-hidden", "true") ]
          [ el "span" ~cls:"card-suit-pip" [ text symbol ] ]
  in
  [
    el "span" ~cls:"card-corner card-corner-top"
      ~attrs:[ ("aria-hidden", "true") ]
      [ el "strong" ~cls:rank_cls [ text rank_str ]; el "span" [ text symbol ] ];
    center;
    el "span" ~cls:"card-corner card-corner-bottom"
      ~attrs:[ ("aria-hidden", "true") ]
      [ el "strong" ~cls:rank_cls [ text rank_str ]; el "span" [ text symbol ] ];
  ]

let card_classes (card : Card.card) ~is_trump ~compact ~winning ~interactive
    ~disabled =
  [
    "playing-card";
    (if Card.is_red_suit card.suit then "is-red" else "is-black");
    (if compact then "is-compact" else "");
    (if is_trump then "is-trump" else "");
    (if winning then "is-winning" else "");
    (if interactive && not disabled then "is-playable" else "");
  ]
  |> List.filter (fun s -> s <> "")
  |> String.concat " "

let render_static_card (card : Card.card) ~is_trump ~compact ~winning =
  let cls =
    card_classes card ~is_trump ~compact ~winning ~interactive:false
      ~disabled:false
  in
  let label =
    Printf.sprintf "%s of %s%s"
      (Card.string_of_rank card.rank)
      (Card.suit_name card.suit)
      (if is_trump then " (trump)" else "")
  in
  el "div" ~cls
    ~attrs:[ ("aria-label", label) ]
    (card_inner_content card ~compact)

let render_interactive_card (card : Card.card) ~is_trump ~disabled =
  let cls =
    card_classes card ~is_trump ~compact:false ~winning:false ~interactive:true
      ~disabled
  in
  let label =
    Printf.sprintf "%s of %s%s%s"
      (Card.string_of_rank card.rank)
      (Card.suit_name card.suit)
      (if is_trump then " (trump)" else "")
      (if disabled then ", not playable right now" else ", play card")
  in
  make_button ~cls ~disabled
    ~attrs:[ ("aria-label", label) ]
    ~on_click:(fun () -> play_human_card card)
    (card_inner_content card ~compact:false)

let render_player_plaque ~uid ~rel_seat ~card_count ~active =
  let team = uid mod 2 in
  let is_keeton = team = 0 in
  let is_me = uid = state.my_pid in
  let name = seat_display_name uid in
  let plaque_cls =
    Printf.sprintf "player-plaque seat-%s%s" (rel_seat_class rel_seat)
      (if active then " is-active" else "")
  in
  let monogram_cls =
    Printf.sprintf "plaque-monogram %s"
      (if is_keeton then "team-keeton" else "team-becker")
  in
  let name_row =
    el "div" ~cls:"plaque-name-row"
      ([
         el "span" ~cls:"plaque-name"
           [ text (if is_me then name ^ " (You)" else name) ];
       ]
      @
      [])
  in
  let meta_row =
    el "div" ~cls:"plaque-meta"
      [
        el "span"
          ~cls:(if is_keeton then "text-keeton" else "text-becker")
          [ text (team_name team) ];
        el "span" ~attrs:[ ("aria-hidden", "true") ] [ text "·" ];
        el "span" ~cls:"tabular-nums"
          [
            text
              (Printf.sprintf "%d %s" card_count
                 (if card_count = 1 then "card" else "cards"));
          ];
        el "span" ~attrs:[ ("aria-hidden", "true") ] [ text "·" ];
        el "span" ~cls:"tabular-nums"
          [ text (Printf.sprintf "%d won" state.tricks_won.(uid)) ];
      ]
  in
  el "div" ~cls:plaque_cls
    ~attrs:(if active then [ ("aria-current", "step") ] else [])
    ([
       el "div" ~cls:monogram_cls [ text (initials_for uid) ];
       el "div" ~cls:"plaque-details" [ name_row; meta_row ];
     ]
    @ if active then [ el "span" ~cls:"turn-tag" [ text "Playing" ] ] else [])
