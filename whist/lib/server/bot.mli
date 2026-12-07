type memory
(** What a bot remembers about the game so far: the cards played in tricks that
    have already finished. *)

val empty_memory : memory
(** [empty_memory] is the memory of a bot at the start of a game: no cards have
    been seen yet. *)

val observe : memory -> Whist.Model.table -> memory
(** [observe mem table] is [mem] updated with every card on [table], which
    should hold a finished trick. *)

val next_move : Whist.Model.player_information -> Whist.Card.card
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

val smart_move : Whist.Model.player_information -> Whist.Card.card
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

val slightly_smarter_move : Whist.Model.player_information -> Whist.Card.card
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

val counting_move : memory -> Whist.Model.player_information -> Whist.Card.card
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
