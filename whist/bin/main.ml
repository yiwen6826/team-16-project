open Js_of_ocaml
open Js_of_ocaml_lwt
open Lwt.Syntax
open Whist

type bot_mode =
  | Smart_bot
  | Classic_bot

type phase =
  | Setup
  | Playing
  | Trick_complete of int
  | Game_complete

type rel_seat =
  | South
  | East
  | North
  | West

type trick_record = {
  trick_number : int;
  round_suit : Card.suit;
  winner_uid : int;
  winning_team : int;
  plays : (int * Card.card) list;
}

type app_state = {
  mutable phase : phase;
  mutable model : Model.state option;
  mutable player_name : string;
  mutable seed_text : string;
  mutable active_seed : int;
  mutable bot_mode : bot_mode;
  mutable tricks_won : int array;
  mutable last_trick : trick_record option;
  mutable status_message : string;
  mutable error_banner : string option;
  mutable rules_open : bool;
  mutable last_trick_open : bool;
  mutable muted : bool;
  mutable gen : int;
}

let doc = Dom_html.document

let state : app_state =
  {
    phase = Setup;
    model = None;
    player_name = "";
    seed_text = "";
    active_seed = 0;
    bot_mode = Smart_bot;
    tricks_won = [| 0; 0; 0; 0 |];
    last_trick = None;
    status_message = "";
    error_banner = None;
    rules_open = false;
    last_trick_open = false;
    muted = false;
    gen = 0;
  }

let hand_button_slots : Dom_html.buttonElement Js.t list ref = ref []

(* ---------- Whist display helpers aligned with Model & Card ---------- *)

let team_name = function
  | 0 -> "Keeton"
  | _ -> "Becker"

let seat_display_name uid =
  match uid with
  | 0 ->
      let trimmed = String.trim state.player_name in
      if trimmed = "" then "Guest Player" else trimmed
  | 1 -> "Lady Rose"
  | 2 -> "Count Bethe"
  | _ -> "Duchess Cook"

let suit_name = function
  | Card.Spades -> "Spades"
  | Card.Hearts -> "Hearts"
  | Card.Clubs -> "Clubs"
  | Card.Diamonds -> "Diamonds"

let suit_symbol = function
  | Card.Spades -> "♠"
  | Card.Hearts -> "♥"
  | Card.Clubs -> "♣"
  | Card.Diamonds -> "♦"

let is_red_suit = function
  | Card.Hearts | Card.Diamonds -> true
  | Card.Spades | Card.Clubs -> false

let rank_order = function
  | Card.Number n -> n
  | Card.Jack -> 11
  | Card.Queen -> 12
  | Card.King -> 13
  | Card.Ace -> 14

let suit_sort_order = function
  | Card.Spades -> 0
  | Card.Hearts -> 1
  | Card.Clubs -> 2
  | Card.Diamonds -> 3

let sort_hand (cards : Card.card list) : Card.card list =
  List.sort
    (fun (a : Card.card) (b : Card.card) ->
      let sd = suit_sort_order a.suit - suit_sort_order b.suit in
      if sd <> 0 then sd else rank_order a.rank - rank_order b.rank)
    cards

let court_title = function
  | Card.Jack -> Some "Jack"
  | Card.Queen -> Some "Queen"
  | Card.King -> Some "King"
  | Card.Ace -> Some "Ace"
  | Card.Number _ -> None

(** Counterclockwise order around the table from South (viewer uid = 0): 0 ->
    South (bottom), 1 -> East (right), 2 -> North (top), 3 -> West (left). *)
let rel_seat_for my_uid target_uid =
  match (target_uid - my_uid + 4) mod 4 with
  | 0 -> South
  | 1 -> East
  | 2 -> North
  | _ -> West

let uid_for_rel_seat my_uid = function
  | South -> my_uid
  | East -> (my_uid + 1) mod 4
  | North -> (my_uid + 2) mod 4
  | West -> (my_uid + 3) mod 4

let rel_seat_class = function
  | South -> "south"
  | East -> "east"
  | North -> "north"
  | West -> "west"

let initials_for uid =
  if uid = 0 then "YOU"
  else
    let parts =
      seat_display_name uid |> String.split_on_char ' '
      |> List.filter (fun s -> s <> "")
    in
    let letters =
      List.map (fun s -> String.make 1 (Char.uppercase_ascii s.[0])) parts
      |> String.concat ""
    in
    let len = String.length letters in
    if len = 0 then Printf.sprintf "P%d" (uid + 1)
    else if len > 2 then String.sub letters (len - 2) 2
    else letters

let is_card_legal st player card =
  try Model.valid_move st player card
  with
  | Exceptions.OutOfOrder | Exceptions.CardNotHeld | Exceptions.IllegalCard ->
    false

let count_table_cards (table : Model.table) =
  Array.fold_left
    (fun acc c ->
      match c with
      | Some _ -> acc + 1
      | None -> acc)
    0 table

(* ---------- DOM & inline SVG builders ---------- *)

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

let icon_volume ~muted =
  if muted then
    icon_svg
      [
        svg_el "polygon" [ ("points", "11 5 6 9 2 9 2 15 6 15 11 19 11 5") ] [];
        svg_el "line"
          [ ("x1", "22"); ("y1", "9"); ("x2", "16"); ("y2", "15") ]
          [];
        svg_el "line"
          [ ("x1", "16"); ("y1", "9"); ("x2", "22"); ("y2", "15") ]
          [];
      ]
  else
    icon_svg
      [
        svg_el "polygon" [ ("points", "11 5 6 9 2 9 2 15 6 15 11 19 11 5") ] [];
        svg_el "path" [ ("d", "M15.54 8.46a5 5 0 0 1 0 7.07") ] [];
        svg_el "path" [ ("d", "M19.07 4.93a10 10 0 0 1 0 14.14") ] [];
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

(* ---------- Rendering reference & forward declaration ---------- *)

let render_ref : (unit -> unit) ref = ref (fun () -> ())
let render () = !render_ref ()

(* ---------- Game actions & Lwt async bot loop ---------- *)

let current_round_turn_status st =
  let p0 = Model.get_player_by_id st 0 in
  let info = Model.get_player_view st p0 in
  let curr_uid = info.pi_current_player in
  if curr_uid = 0 then
    match info.pi_current_suit with
    | None -> "Your turn to open the round"
    | Some s ->
        let has_suit =
          List.exists (fun (c : Card.card) -> c.suit = s) info.pi_current_cards
        in
        if has_suit then Printf.sprintf "Your turn — follow %s" (suit_name s)
        else "Your turn — play any card"
  else Printf.sprintf "%s is considering a card…" (seat_display_name curr_uid)

let choose_bot_card info =
  match state.bot_mode with
  | Smart_bot -> Bot.smart_move info
  | Classic_bot -> Bot.next_move info

let rec advance_after_play ~gen =
  if state.gen <> gen then Lwt.return_unit
  else
    match state.model with
    | None -> Lwt.return_unit
    | Some st ->
        let p0 = Model.get_player_by_id st 0 in
        let info = Model.get_player_view st p0 in
        if count_table_cards info.pi_table = 4 then begin
          let st_scored = Model.end_round st in
          let winner_uid = Model.get_round_winner st_scored in
          let winning_team = winner_uid mod 2 in
          let round_suit =
            match info.pi_current_suit with
            | Some s -> s
            | None -> info.pi_trump
          in
          let plays =
            List.init 4 (fun uid ->
                match info.pi_table.(uid) with
                | Some card -> Some (uid, card)
                | None -> None)
            |> List.filter_map Fun.id
          in
          state.tricks_won.(winner_uid) <- state.tricks_won.(winner_uid) + 1;
          state.last_trick <-
            Some
              {
                trick_number = info.pi_round_number + 1;
                round_suit;
                winner_uid;
                winning_team;
                plays;
              };
          state.model <- Some st_scored;
          state.phase <- Trick_complete winner_uid;
          state.status_message <-
            Printf.sprintf "%s (%s) wins Round %d"
              (seat_display_name winner_uid)
              (team_name winning_team) (info.pi_round_number + 1);
          render ();
          let* () = Lwt_js.sleep 1.15 in
          if state.gen <> gen then Lwt.return_unit
          else
            let st_next = Model.new_round st_scored in
            let next_info =
              Model.get_player_view st_next (Model.get_player_by_id st_next 0)
            in
            state.model <- Some st_next;
            if next_info.pi_round_number >= 13 then begin
              let t0, t1 = Model.get_team_scores st_next in
              let winning_team = if t0 > t1 then 0 else 1 in
              state.phase <- Game_complete;
              state.status_message <-
                Printf.sprintf "%s wins the 13-round game (%d–%d)"
                  (team_name winning_team) (max t0 t1) (min t0 t1);
              render ();
              Lwt.return_unit
            end
            else begin
              state.phase <- Playing;
              state.status_message <- current_round_turn_status st_next;
              render ();
              run_bot_turns ~gen
            end
        end
        else begin
          state.phase <- Playing;
          state.status_message <- current_round_turn_status st;
          render ();
          run_bot_turns ~gen
        end

and run_bot_turns ~gen =
  if state.gen <> gen || state.phase <> Playing then Lwt.return_unit
  else
    match state.model with
    | None -> Lwt.return_unit
    | Some st -> (
        let curr_player = Model.get_current_player st in
        let curr_uid = Model.get_user_id curr_player in
        if curr_uid = 0 then Lwt.return_unit
        else
          let* () = Lwt_js.sleep 0.58 in
          if state.gen <> gen || state.phase <> Playing then Lwt.return_unit
          else
            match state.model with
            | None -> Lwt.return_unit
            | Some latest ->
                let player = Model.get_current_player latest in
                if Model.get_user_id player = 0 then Lwt.return_unit
                else
                  let info = Model.get_player_view latest player in
                  let chosen = choose_bot_card info in
                  let next_st = Model.make_move latest player chosen in
                  state.model <- Some next_st;
                  advance_after_play ~gen)

let start_new_deal ?(from_setup = false) () =
  let parsed_seed =
    let trimmed = String.trim state.seed_text in
    if trimmed = "" then Ok (Random.int 999999 + 1)
    else
      match int_of_string_opt trimmed with
      | Some n -> Ok n
      | None ->
          Error "Please enter a valid integer seed, or leave blank for random."
  in
  match parsed_seed with
  | Error msg when from_setup ->
      state.error_banner <- Some msg;
      render ()
  | Error _ | Ok _ ->
      let seed =
        match parsed_seed with
        | Ok n -> if from_setup then n else Random.int 999999 + 1
        | Error _ -> Random.int 999999 + 1
      in
      state.gen <- state.gen + 1;
      let rng = Random.State.make [| seed |] in
      let st = Model.init rng in
      state.model <- Some st;
      state.active_seed <- seed;
      state.tricks_won <- [| 0; 0; 0; 0 |];
      state.last_trick <- None;
      state.last_trick_open <- false;
      state.error_banner <- None;
      state.phase <- Playing;
      state.status_message <- current_round_turn_status st;
      render ()

let return_to_setup () =
  state.gen <- state.gen + 1;
  state.phase <- Setup;
  state.model <- None;
  state.last_trick <- None;
  state.last_trick_open <- false;
  state.error_banner <- None;
  render ()

let play_human_card (card : Card.card) =
  match (state.phase, state.model) with
  | Playing, Some st -> (
      let p0 = Model.get_player_by_id st 0 in
      try
        if Model.valid_move st p0 card then begin
          let next_st = Model.make_move st p0 card in
          state.model <- Some next_st;
          state.error_banner <- None;
          let gen = state.gen in
          Lwt.async (fun () -> advance_after_play ~gen)
        end
      with
      | Exceptions.OutOfOrder ->
          state.error_banner <- Some "It is not your turn right now.";
          render ()
      | Exceptions.CardNotHeld ->
          state.error_banner <- Some "You do not hold that card.";
          render ()
      | Exceptions.IllegalCard ->
          state.error_banner <-
            Some "You must follow the round suit while you hold it.";
          render ())
  | _ -> ()

(* ---------- UI Sub-components ---------- *)

let render_card_back ~size =
  el "div"
    ~cls:(Printf.sprintf "card-back-tile card-back-%s" size)
    ~attrs:[ ("aria-hidden", "true") ]
    [ el "span" [ text "W" ] ]

let card_inner_content (card : Card.card) ~compact =
  let symbol = suit_symbol card.suit in
  let rank_str = Card.string_of_rank card.rank in
  let rank_cls = if card.rank = Card.Number 10 then "rank-ten" else "" in
  let center =
    match (court_title card.rank, compact) with
    | Some _, false ->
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
    (if is_red_suit card.suit then "is-red" else "is-black");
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
      (suit_name card.suit)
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
      (suit_name card.suit)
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
  let is_me = uid = 0 in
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
      if is_me then [] else [ el "span" ~cls:"seat-state-note" [ text "Bot" ] ]
      )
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

(* ---------- Modals ---------- *)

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
                  text " to inspect the last round and ";
                  el "kbd" [ text "R" ];
                  text " for rules. ";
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
                         (suit_symbol trick.round_suit)
                         (suit_name trick.round_suit));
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
            let uid = uid_for_rel_seat 0 rel in
            let play_opt = List.assoc_opt uid trick.plays in
            let is_winner = uid = trick.winner_uid in
            let label =
              let base =
                if uid = 0 then seat_display_name uid ^ " (You)"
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

(* ---------- Topbar ---------- *)

let render_topbar () =
  let center =
    match state.model with
    | Some st when state.phase <> Setup ->
        let p0 = Model.get_player_by_id st 0 in
        let info = Model.get_player_view st p0 in
        let t0, t1 = Model.get_team_scores st in
        let display_round =
          if info.pi_round_number >= 13 then 13 else info.pi_round_number + 1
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
          [ el "span" [ text "13-Round Partnership Whist Salon" ] ]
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
    @
    if state.phase <> Setup then
      [
        (make_button ~cls:"new-deal-btn"
           ~on_click:(fun () -> start_new_deal ())
           [ text "New Deal" ]
          :> Dom.node Js.t);
      ]
    else []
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

(* ---------- Setup Salon View (Solo vs 3 OCaml Bots) ---------- *)

let render_setup_view () =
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

  let seed_input = Dom_html.createInput ~_type:(Js.string "text") doc in
  seed_input##.id := Js.string "seed-input";
  seed_input##.className := Js.string "lobby-input tabular-nums";
  seed_input##.maxLength := 10;
  seed_input##.placeholder := Js.string "Random if blank";
  seed_input##.value := Js.string state.seed_text;
  seed_input##.oninput :=
    Dom_html.handler (fun _ ->
        state.seed_text <- Js.to_string seed_input##.value;
        Js._true);

  let smart_btn =
    make_button
      ~cls:
        (if state.bot_mode = Smart_bot then "target-btn is-selected"
         else "target-btn")
      ~on_click:(fun () ->
        state.bot_mode <- Smart_bot;
        render ())
      [ text "Smart Bot" ]
  in
  let classic_btn =
    make_button
      ~cls:
        (if state.bot_mode = Classic_bot then "target-btn is-selected"
         else "target-btn")
      ~on_click:(fun () ->
        state.bot_mode <- Classic_bot;
        render ())
      [ text "Classic Bot" ]
  in

  let form = Dom_html.createForm doc in
  form##.className := Js.string "lobby-card";
  form##.onsubmit :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        start_new_deal ~from_setup:true ();
        Js._false);

  let submit_btn = Dom_html.createButton ~_type:(Js.string "submit") doc in
  submit_btn##.className := Js.string "btn-primary-gold w-full";
  Dom.appendChild submit_btn (text "Deal Cards & Begin 13 Rounds");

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
  in

  let form_children =
    [
      el "div" ~cls:"setup-fields-grid"
        [
          el "div" ~cls:"lobby-field-group"
            [
              el "label" ~cls:"lobby-label"
                ~attrs:[ ("for", "player-name-input") ]
                [ text "Your Table Name (Seat 1)" ];
              (name_input :> Dom.node Js.t);
            ];
          el "div" ~cls:"lobby-field-group"
            [
              el "label" ~cls:"lobby-label"
                ~attrs:[ ("for", "seed-input") ]
                [ text "Shuffle Seed (Optional)" ];
              (seed_input :> Dom.node Js.t);
            ];
        ];
      el "div" ~cls:"lobby-field-group"
        [
          el "span" ~cls:"lobby-label" [ text "Bot Strategy" ];
          el "div" ~cls:"target-toggle-group"
            [ (smart_btn :> Dom.node Js.t); (classic_btn :> Dom.node Js.t) ];
        ];
      el "div" ~cls:"setup-roster-preview"
        [
          roster_item 1 (seat_display_name 0) "You · South" true;
          roster_item 2 (seat_display_name 1) "Bot · East" false;
          roster_item 3 (seat_display_name 2) "Partner Bot · North" true;
          roster_item 4 (seat_display_name 3) "Bot · West" false;
        ];
      (submit_btn :> Dom.node Js.t);
    ]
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
                "Play all 13 rounds with your partner against three bots. \
                 Turns move counterclockwise (Seat 1 → 2 → 3 → 4), and the \
                 partnership with the most points wins.";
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

(* ---------- Active Table View ---------- *)

let render_table_view st =
  hand_button_slots := [];
  let p0 = Model.get_player_by_id st 0 in
  let info = Model.get_player_view st p0 in
  let t0, t1 = Model.get_team_scores st in
  let completed_rounds = t0 + t1 in
  let display_round =
    if info.pi_round_number >= 13 then 13 else info.pi_round_number + 1
  in
  let is_my_turn = state.phase = Playing && info.pi_current_player = 0 in
  let sorted_hand = sort_hand info.pi_current_cards in
  let legal_count =
    List.fold_left
      (fun acc card -> if is_card_legal st p0 card then acc + 1 else acc)
      0 sorted_hand
  in

  let round_suit_node =
    match info.pi_current_suit with
    | None -> el "strong" [ text "Not set yet" ]
    | Some s ->
        el "strong"
          ~cls:(if is_red_suit s then "suit-inline-red" else "suit-inline-dark")
          [ text (Printf.sprintf "%s %s" (suit_symbol s) (suit_name s)) ]
  in

  let setup_btn =
    make_button ~cls:"status-inline-action" ~on_click:return_to_setup
      [ icon_logout (); el "span" [ text "Setup" ] ]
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
        el "span" ~cls:"status-sep"
          ~attrs:[ ("aria-hidden", "true") ]
          [ text "·" ];
        el "span" ~cls:"tabular-nums"
          [ text (Printf.sprintf "Seed #%d" state.active_seed) ];
        (setup_btn :> Dom.node Js.t);
      ]
  in

  let plaques =
    List.init 4 (fun uid ->
        let view = Model.get_player_view st (Model.get_player_by_id st uid) in
        render_player_plaque ~uid ~rel_seat:(rel_seat_for 0 uid)
          ~card_count:(List.length view.pi_current_cards)
          ~active:(state.phase = Playing && info.pi_current_player = uid))
  in

  let opponent_fans =
    List.map
      (fun rel ->
        let uid = uid_for_rel_seat 0 rel in
        let view = Model.get_player_view st (Model.get_player_by_id st uid) in
        let count = List.length view.pi_current_cards in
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
      ~attrs:[ ("aria-label", "Trump suit is " ^ suit_name info.pi_trump) ]
      [
        el "span"
          ~cls:
            (Printf.sprintf "trump-suit-glyph %s"
               (if is_red_suit info.pi_trump then "is-red" else "is-black"))
          ~attrs:[ ("aria-hidden", "true") ]
          [ text (suit_symbol info.pi_trump) ];
        el "div" ~cls:"trump-copy"
          [
            el "span" ~cls:"trump-kicker" [ text "Trump Suit" ];
            el "span" ~cls:"trump-value" [ text (suit_name info.pi_trump) ];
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
        " collect-" ^ rel_seat_class (rel_seat_for 0 winner_uid)
    | _ -> ""
  in

  let trick_cards =
    List.init 4 (fun uid ->
        match info.pi_table.(uid) with
        | None -> None
        | Some card ->
            let rel = rel_seat_for 0 uid in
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
                   render_static_card card
                     ~is_trump:(card.suit = info.pi_trump)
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
                   (seat_display_name info.pi_current_player));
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
                (make_button ~cls:"btn-primary-gold w-full"
                   ~on_click:(fun () -> start_new_deal ())
                   [ text "Play Again" ]
                  :> Dom.node Js.t);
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
    match (is_my_turn, info.pi_current_suit) with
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
        let disabled = (not is_my_turn) || not (is_card_legal st p0 card) in
        let btn =
          render_interactive_card card
            ~is_trump:(card.suit = info.pi_trump)
            ~disabled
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

  let bot_label =
    match state.bot_mode with
    | Smart_bot -> "Smart Bot"
    | Classic_bot -> "Classic Bot"
  in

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
            el "span" ~cls:"salon-footer-crest" [ text bot_label ];
            el "span" [ text "Press R for Rules · L for Last Round" ];
          ];
      ]
  in
  el "section" ~cls:"game-room" section_children

(* ---------- Root render ---------- *)

let render_app () =
  match Dom_html.getElementById_opt "root" with
  | None -> ()
  | Some root ->
      while Js.Opt.test root##.firstChild do
        Js.Opt.iter root##.firstChild (fun child -> Dom.removeChild root child)
      done;
      let body =
        match (state.phase, state.model) with
        | Setup, _ | _, None -> render_setup_view ()
        | _, Some st -> render_table_view st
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

(* ---------- Keyboard shortcuts & browser boot ---------- *)

let is_typing_in_input (ev : Dom_html.keyboardEvent Js.t) =
  Js.Opt.case ev##.target
    (fun () -> false)
    (fun target ->
      let tag = String.uppercase_ascii (Js.to_string target##.tagName) in
      tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT")

let setup_keyboard_shortcuts () =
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
        | "m" ->
            state.muted <- not state.muted;
            render ();
            Js._true
        | _ -> Js._true)

let () =
  Random.self_init ();
  Lwt.async (fun () ->
      let* _ = Lwt_js_events.onload () in
      setup_keyboard_shortcuts ();
      render ();
      Lwt.return_unit)
