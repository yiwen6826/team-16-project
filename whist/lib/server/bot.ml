type memory = {
  played : Whist.Card.card list; (* every card from finished tricks *)
}

(** [empty_memory] is the memory of a bot at the start of a game: no cards have
    been seen yet. *)
let empty_memory = { played = [] }

(** [observe mem table] is [mem] updated with every card on [table], which
    should hold a finished trick. *)
let observe mem (table : Whist.Model.table) =
  let trick =
    List.filter_map Fun.id (Array.to_list (Whist.Model.array_of_table table))
  in
  { played = trick @ mem.played }

(** [rank_value rank] is the numeric strength of [rank]: [n] for [Number n],
    then 11 for Jack, 12 for Queen, 13 for King and 14 for Ace. *)
let rank_value (rank : Whist.Card.rank) =
  match rank with
  | Number n -> n
  | Jack -> 11
  | Queen -> 12
  | King -> 13
  | Ace -> 14

(** [highest cards] is the card in [cards] with the highest rank. If several
    cards share the highest rank, any one of them may be returned. Raises:
    [Failure] if [cards] is empty. *)
let highest cards =
  match cards with
  | first :: rest ->
      List.fold_left
        (fun (acc : Whist.Card.card) (a : Whist.Card.card) ->
          if rank_value acc.rank > rank_value a.rank then acc else a)
        first rest
  | _ -> failwith "highest: empty list"

(** [lowest cards] is the card in [cards] with the lowest rank. If several cards
    share the lowest rank, any one of them may be returned. Raises: [Failure] if
    [cards] is empty. *)
let lowest cards =
  match cards with
  | first :: rest ->
      List.fold_left
        (fun (acc : Whist.Card.card) (a : Whist.Card.card) ->
          if rank_value acc.rank < rank_value a.rank then acc else a)
        first rest
  | _ -> failwith "lowest: empty list"

(** [next_move info] is the card the bot plays given the game state [info]. The
    bot follows a fixed, simple strategy and does not consider the cards already
    on the table or which team it is on:
    - If the bot is the first player to go ([info.pi_current_suit] is [None]),
      it plays its highest-ranked non-trump card, or its highest-ranked trump if
      it only holds trump cards.
    - If it holds cards of the led suit, it plays the highest-ranked of them.
    - Otherwise, if it holds trump cards, it plays the lowest-ranked trump.
    - Otherwise, it plays its lowest-ranked card of any suit.

    Ranks are ordered 2 < 3 < ... < 10 < Jack < Queen < King < Ace. When several
    cards share the same rank, any of them may be chosen. Requires:
    [info.pi_current_cards] is non-empty. Raises: [Failure] if
    [info.pi_current_cards] is empty. *)
let next_move { Whist.Model.pi_current_suit; pi_trump; pi_current_cards; _ } =
  Unix.sleep 1;
  let open Whist in
  match pi_current_suit with
  | None ->
      let non_trump_cards =
        List.filter
          (fun (card : Whist.Card.card) -> card.suit <> pi_trump)
          (Whist.Model.list_of_hand pi_current_cards)
      in
      if non_trump_cards <> [] then highest non_trump_cards
      else highest (Whist.Model.list_of_hand pi_current_cards)
  | Some s ->
      let current_suit_cards =
        List.filter
          (fun (card : Card.card) -> card.suit = s)
          (Model.list_of_hand pi_current_cards)
      in
      if current_suit_cards <> [] then highest current_suit_cards
      else
        let trump_suit_cards =
          List.filter
            (fun (card : Whist.Card.card) -> card.suit = pi_trump)
            (Whist.Model.list_of_hand pi_current_cards)
        in
        if trump_suit_cards <> [] then lowest trump_suit_cards
        else lowest (Whist.Model.list_of_hand pi_current_cards)

(** [longest hands] is the longest list in [hands]. If several lists share the
    greatest length, the last one is returned. Raises: [Failure] if [hands] is
    empty. *)
let longest hands =
  match hands with
  | first :: rest ->
      List.fold_left
        (fun acc hand ->
          if List.length acc > List.length hand then acc else hand)
        first rest
  | [] -> failwith "longest: empty list"

(** [shortest hands] is the shortest list in [hands]. If several lists share the
    smallest length, the last one is returned. Raises: [Failure] if [hands] is
    empty. *)
let shortest hands =
  match hands with
  | first :: rest ->
      List.fold_left
        (fun acc hand ->
          if List.length acc < List.length hand then acc else hand)
        first rest
  | [] -> failwith "shortest: empty list"

(** [beats trump c w] is [true] if card [c] would win against card [w] when
    [trump] is the trump suit: either [c] has the same suit as [w] and a higher
    rank, or [c] is a trump and [w] is not. A card of a different non-trump suit
    never beats [w]. *)
let beats trump (c : Whist.Card.card) (w : Whist.Card.card) =
  (c.suit = w.suit && rank_value c.rank > rank_value w.rank)
  || (c.suit = trump && w.suit <> trump)

(** [current_winner trump led played] is the card currently winning a trick in
    which [played] are the cards played so far, [led] is the led suit, and
    [trump] is the trump suit. It is the highest trump in [played] if any trump
    has been played, and otherwise the highest card of suit [led]. Requires:
    [played] contains at least one card of suit [led] or of suit [trump]. *)
let current_winner trump led (played : Whist.Card.card list) =
  let open Whist in
  let trumps = List.filter (fun (c : Card.card) -> c.suit = trump) played in
  if trumps <> [] then highest trumps
  else
    let led_cards =
      List.filter (fun (c : Whist.Card.card) -> c.suit = led) played
    in
    highest led_cards

(** [partner_winning my_id table curr_winner] is [true] if the partner of player
    [my_id] has played [curr_winner] on [table], meaning the partner is
    currently winning the trick. The partner is the player with id
    [(my_id + 2) mod 4]. It is [false] if the partner has not played yet.
    Requires: [my_id] is between 0 and 3. *)
let partner_winning my_id (table : Whist.Model.table) curr_winner =
  let partner_id = (my_id + 2) mod 4 in
  match (Whist.Model.array_of_table table).(partner_id) with
  | None -> false
  | Some card -> card = curr_winner

(** [smart_move info] is the card a stronger bot plays given the game state
    [info]. Unlike [next_move], it looks at the cards already on the table and
    avoids beating its partner (the player whose id is
    [(info.pi_my_uid + 2) mod 4]):
    - If the bot is leading ([info.pi_current_suit] is [None]), it plays a
      non-trump Ace if it holds one. Otherwise it plays the highest card of its
      longest non-trump suit, or its highest trump if it holds only trump.
    - If it holds cards of the led suit and its partner is currently winning the
      trick, it plays its lowest card of the led suit.
    - If it holds cards of the led suit and its partner is not winning, it plays
      its lowest card of that suit that beats the current winning card, or its
      lowest card of that suit if none can win.
    - If it holds no cards of the led suit and its partner is not winning, it
      plays its lowest trump that beats the current winning card, if any.
    - Otherwise, it plays its lowest non-trump card, or its lowest trump if it
      holds only trump.

    The current winning card is the highest trump on the table, or the highest
    card of the led suit if no trump has been played. Ranks are ordered 2 < 3 <
    ... < 10 < Jack < Queen < King < Ace, and ties may be broken either way.
    Requires: [info.pi_current_cards] is non-empty, and if
    [info.pi_current_suit] is [Some s], [info.pi_table] holds at least one card
    of suit [s]. Raises: [Failure] if [info.pi_current_cards] is empty. *)
let smart_move
    {
      Whist.Model.pi_current_suit = current_suit;
      pi_trump = trump;
      pi_current_cards = current_cards;
      pi_table = table;
      pi_my_uid = my_uid;
      _;
    } =
  Unix.sleep 1;
  let open Whist in
  match current_suit with
  | None -> (
      let non_trump_cards =
        List.filter
          (fun (card : Whist.Card.card) -> card.suit <> trump)
          (Whist.Model.list_of_hand current_cards)
      in
      let aces =
        List.filter
          (fun (card : Whist.Card.card) -> card.rank = Ace)
          non_trump_cards
      in
      match aces with
      | first :: _ -> first
      | [] -> (
          let non_trump_suits =
            List.filter
              (fun (suit : Whist.Card.suit) -> suit <> trump)
              ([ Hearts; Spades; Diamonds; Clubs ] : Whist.Card.suit list)
          in
          let suit_hands =
            List.map
              (fun suit ->
                List.filter
                  (fun (card : Whist.Card.card) -> card.suit = suit)
                  (Whist.Model.list_of_hand current_cards))
              non_trump_suits
          in
          let non_empty = List.filter (fun hand -> hand <> []) suit_hands in
          match non_empty with
          | [] -> highest (Whist.Model.list_of_hand current_cards)
          | _ -> highest (longest non_empty)))
  | Some v ->
      let played =
        List.filter_map Fun.id (Array.to_list (Model.array_of_table table))
      in
      let winner = current_winner trump v played in
      let partner_wins = partner_winning my_uid table winner in
      let led_suit_cards =
        List.filter
          (fun (c : Whist.Card.card) -> c.suit = v)
          (Whist.Model.list_of_hand current_cards)
      in
      if led_suit_cards <> [] then
        if partner_wins then lowest led_suit_cards
        else
          let beats_winner =
            List.filter
              (fun (c : Whist.Card.card) -> beats trump c winner)
              led_suit_cards
          in
          if beats_winner <> [] then lowest beats_winner
          else lowest led_suit_cards
      else
        let beats_winner_trumps =
          List.filter
            (fun (c : Whist.Card.card) ->
              c.suit = trump && beats trump c winner)
            (Whist.Model.list_of_hand current_cards)
        in
        if (not partner_wins) && beats_winner_trumps <> [] then
          lowest beats_winner_trumps
        else
          let non_trump_cards =
            List.filter
              (fun (c : Whist.Card.card) -> c.suit <> trump)
              (Whist.Model.list_of_hand current_cards)
          in
          if non_trump_cards <> [] then lowest non_trump_cards
          else lowest (Whist.Model.list_of_hand current_cards)

(** [opponent_following id table] is [true] if at least one opponent of player
    [id] has not yet played a card on [table], meaning an opponent will play
    after player [id] in the current trick. The opponents of player [id] are the
    players with ids [(id + 1) mod 4] and [(id + 3) mod 4]. Requires: [id] is
    between 0 and 3. *)
let opponent_following id (table : Whist.Model.table) =
  let t = Whist.Model.array_of_table table in
  let op1 = (id + 1) mod 4 in
  let op2 = (id + 3) mod 4 in
  t.(op1) = None || t.(op2) = None

(** [slightly_smarter_move info] is the card the strongest bot plays given the
    game state [info]. It follows the same strategy as [smart_move], with three
    changes:
    - When leading, if it has no non-trump Ace but holds at least one trump and
      has a non-trump suit with only one card, it plays that card (the lowest
      such card if there are several), so it can trump that suit later.
    - When it can win the trick with a card of the led suit and an opponent
      still has to play after it, it plays its highest winning card instead of
      its cheapest, so the opponent is less likely to beat it.
    - When it cannot follow suit and does not trump, it plays the lowest card of
      its shortest non-trump suit, instead of its lowest non-trump card, so it
      runs out of that suit sooner.

    In full:
    - Leading ([info.pi_current_suit] is [None]): a non-trump Ace if it holds
      one; otherwise a single card of a non-trump suit if it also holds trump;
      otherwise the highest card of its longest non-trump suit; or its highest
      trump if it holds only trump.
    - Holding the led suit: its lowest card of that suit if its partner is
      winning; otherwise its highest winning card if an opponent plays after it,
      or its cheapest winning card if not; or its lowest card of that suit if
      none can win.
    - Not holding the led suit: its lowest trump that beats the current winning
      card, if its partner is not winning and it has one; otherwise the lowest
      card of its shortest non-trump suit, or its lowest trump if it holds only
      trump.

    The partner of the bot is the player with id [(info.pi_my_uid + 2) mod 4].
    The current winning card is the highest trump on the table, or the highest
    card of the led suit if no trump has been played. Ranks are ordered 2 < 3 <
    ... < 10 < Jack < Queen < King < Ace, and ties may be broken either way.
    Requires: [info.pi_current_cards] is non-empty, and if
    [info.pi_current_suit] is [Some s], [info.pi_table] holds at least one card
    of suit [s]. Raises: [Failure] if [info.pi_current_cards] is empty. *)
let slightly_smarter_move
    {
      Whist.Model.pi_current_suit = current_suit;
      pi_trump = trump;
      pi_current_cards = hand;
      pi_table = table;
      pi_my_uid = my_uid;
      _;
    } =
  Unix.sleep 1;
  let open Whist in
  let current_cards = Model.list_of_hand hand in
  match current_suit with
  | None -> (
      let non_trump_cards =
        List.filter (fun (card : Card.card) -> card.suit <> trump) current_cards
      in
      let aces =
        List.filter (fun (card : Card.card) -> card.rank = Ace) non_trump_cards
      in
      match aces with
      | first :: _ -> first
      | [] -> (
          let trump_cards =
            List.filter
              (fun (card : Card.card) -> card.suit = trump)
              current_cards
          in
          let non_trump_suits =
            List.filter
              (fun (suit : Card.suit) -> suit <> trump)
              ([ Hearts; Spades; Diamonds; Clubs ] : Card.suit list)
          in
          let suit_hands =
            List.map
              (fun suit ->
                List.filter
                  (fun (card : Card.card) -> card.suit = suit)
                  current_cards)
              non_trump_suits
          in
          let non_empty = List.filter (fun hand -> hand <> []) suit_hands in
          let length_of_one =
            List.filter (fun hand -> List.length hand = 1) non_empty
          in
          if trump_cards <> [] && length_of_one <> [] then
            lowest (List.concat length_of_one)
          else
            match non_empty with
            | [] -> highest current_cards
            | _ -> highest (longest non_empty)))
  | Some v ->
      let played =
        List.filter_map Fun.id (Array.to_list (Model.array_of_table table))
      in
      let winner = current_winner trump v played in
      let partner_wins = partner_winning my_uid table winner in
      let opp_after = opponent_following my_uid table in
      let led_suit_cards =
        List.filter (fun (c : Card.card) -> c.suit = v) current_cards
      in
      if led_suit_cards <> [] then
        if partner_wins then lowest led_suit_cards
        else
          let beats_winner =
            List.filter
              (fun (c : Card.card) -> beats trump c winner)
              led_suit_cards
          in
          if beats_winner <> [] then
            if opp_after then highest beats_winner else lowest beats_winner
          else lowest led_suit_cards
      else
        let beats_winner_trumps =
          List.filter
            (fun (c : Card.card) -> c.suit = trump && beats trump c winner)
            current_cards
        in
        if (not partner_wins) && beats_winner_trumps <> [] then
          lowest beats_winner_trumps
        else
          let non_trump_suits =
            List.filter
              (fun (suit : Card.suit) -> suit <> trump)
              ([ Hearts; Spades; Diamonds; Clubs ] : Card.suit list)
          in
          let suit_hands =
            List.map
              (fun suit ->
                List.filter
                  (fun (card : Card.card) -> card.suit = suit)
                  current_cards)
              non_trump_suits
          in
          let non_empty = List.filter (fun hand -> hand <> []) suit_hands in
          if non_empty = [] then lowest current_cards
          else lowest (shortest non_empty)

(** [unseen mem hand table] is every card that could still be in another
    player's hand: the full deck minus the cards in [mem] (earlier tricks), the
    cards in [hand], and the cards on [table]. *)
let unseen mem (hand : Whist.Card.card list) (table : Whist.Model.table) =
  let on_table =
    List.filter_map Fun.id (Array.to_list (Whist.Model.array_of_table table))
  in
  List.filter
    (fun card ->
      (not (List.mem card mem.played))
      && (not (List.mem card hand))
      && not (List.mem card on_table))
    (Array.to_list Whist.Card.full_deck)

(** [sure_winner unseen card] is [true] if no card in [unseen] has the same suit
    as [card] and a higher rank, so no other player can beat [card] within its
    suit. *)
let sure_winner unseen (card : Whist.Card.card) =
  not
    (List.exists
       (fun (u : Whist.Card.card) ->
         u.suit = card.suit && rank_value u.rank > rank_value card.rank)
       unseen)

(** [trumps_out unseen trump] is the number of trumps in [unseen], meaning the
    trumps other players could still hold. *)
let trumps_out unseen trump =
  List.length (List.filter (fun (u : Whist.Card.card) -> u.suit = trump) unseen)

(** [counting_move mem info] is the card the card-counting bot plays, using its
    memory [mem] of the cards played in earlier tricks. It follows the same
    strategy as [slightly_smarter_move], with four changes that use the
    {i unseen} cards: those not in [mem], not in its hand and not on the table,
    which only the other players can hold. A {i sure winner} is a card that no
    unseen card of the same suit outranks.
    - When leading, if its highest trump is a sure winner, other players may
      still hold trumps, and it holds at least as many trumps as the other
      players could, it leads that trump to draw out their trumps.
    - Otherwise, when leading, it plays its lowest non-trump sure winner if it
      has one, before falling back to [slightly_smarter_move]'s leading rules.
    - When its partner is winning the trick but the partner's card is not a sure
      winner and an opponent still has to play, it plays its lowest card of the
      led suit that is a sure winner and beats the current winning card, if it
      has one, so the team keeps the trick. Otherwise it plays its lowest card
      of the led suit, as before.
    - When it cannot follow suit and does not trump, it discards the lowest card
      of its shortest non-trump suit among cards that are not sure winners, and
      only discards a sure winner if it holds nothing else outside trump.

    A sure winner can still be beaten by a trump from a player who has no cards
    of its suit. The partner of the bot is the player with id
    [(info.pi_my_uid + 2) mod 4]. Ranks are ordered 2 < 3 < ... < 10 < Jack <
    Queen < King < Ace, and ties may be broken either way. Requires:
    [info.pi_current_cards] is non-empty, [mem] holds only cards from finished
    tricks of the current game, and if [info.pi_current_suit] is [Some s],
    [info.pi_table] holds at least one card of suit [s]. Raises: [Failure] if
    [info.pi_current_cards] is empty. *)
let counting_move (mem : memory)
    {
      Whist.Model.pi_current_suit = current_suit;
      pi_trump = trump;
      pi_current_cards = hand;
      pi_table = table;
      pi_my_uid = my_uid;
      _;
    } =
  Unix.sleep 1;
  let open Whist in
  let current_cards = Model.list_of_hand hand in
  let uns = unseen mem current_cards table in
  match current_suit with
  | None -> (
      let trumps =
        List.filter (fun (card : Card.card) -> card.suit = trump) current_cards
      in
      if
        trumps <> []
        && sure_winner uns (highest trumps)
        && trumps_out uns trump > 0
        && trumps_out uns trump <= List.length trumps
      then highest trumps
      else
        let non_trump_cards =
          List.filter
            (fun (card : Card.card) -> card.suit <> trump)
            current_cards
        in
        let sure_non_trump = List.filter (sure_winner uns) non_trump_cards in
        if sure_non_trump <> [] then lowest sure_non_trump
        else
          let aces =
            List.filter
              (fun (card : Card.card) -> card.rank = Ace)
              non_trump_cards
          in
          match aces with
          | first :: _ -> first
          | [] -> (
              let non_trump_suits =
                List.filter
                  (fun (suit : Card.suit) -> suit <> trump)
                  ([ Hearts; Spades; Diamonds; Clubs ] : Card.suit list)
              in
              let suit_hands =
                List.map
                  (fun suit ->
                    List.filter
                      (fun (card : Card.card) -> card.suit = suit)
                      current_cards)
                  non_trump_suits
              in
              let non_empty = List.filter (fun hand -> hand <> []) suit_hands in
              let length_of_one =
                List.filter (fun hand -> List.length hand = 1) non_empty
              in
              if trumps <> [] && length_of_one <> [] then
                lowest (List.concat length_of_one)
              else
                match non_empty with
                | [] -> highest current_cards
                | _ -> highest (longest non_empty)))
  | Some v ->
      let played =
        List.filter_map Fun.id (Array.to_list (Model.array_of_table table))
      in
      let winner = current_winner trump v played in
      let partner_wins = partner_winning my_uid table winner in
      let opp_after = opponent_following my_uid table in
      let led_suit_cards =
        List.filter (fun (c : Card.card) -> c.suit = v) current_cards
      in
      if led_suit_cards <> [] then
        if partner_wins then
          let backups =
            List.filter
              (fun (c : Card.card) -> beats trump c winner && sure_winner uns c)
              led_suit_cards
          in
          if (not (sure_winner uns winner)) && opp_after && backups <> [] then
            lowest backups
          else lowest led_suit_cards
        else
          let beats_winner =
            List.filter
              (fun (c : Card.card) -> beats trump c winner)
              led_suit_cards
          in
          if beats_winner <> [] then
            if opp_after then highest beats_winner else lowest beats_winner
          else lowest led_suit_cards
      else
        let beats_winner_trumps =
          List.filter
            (fun (c : Card.card) -> c.suit = trump && beats trump c winner)
            current_cards
        in
        if (not partner_wins) && beats_winner_trumps <> [] then
          lowest beats_winner_trumps
        else
          let non_trump_suits =
            List.filter
              (fun (suit : Card.suit) -> suit <> trump)
              ([ Hearts; Spades; Diamonds; Clubs ] : Card.suit list)
          in
          let suit_hands =
            List.map
              (fun suit ->
                List.filter
                  (fun (card : Card.card) -> card.suit = suit)
                  current_cards)
              non_trump_suits
          in
          let non_empty = List.filter (fun hand -> hand <> []) suit_hands in
          let no_sure =
            List.filter
              (fun hand -> hand <> [])
              (List.map
                 (List.filter (fun c -> not (sure_winner uns c)))
                 non_empty)
          in
          if non_empty = [] then lowest current_cards
          else if no_sure <> [] then lowest (shortest no_sure)
          else lowest (shortest non_empty)
