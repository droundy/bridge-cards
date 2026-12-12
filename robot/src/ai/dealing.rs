//! Dealing the pack to four hands that each fit given bounds: the dealer of
//! the competitive judgement ([`super::compete`]).  It knows nothing of
//! bidding, only of the bounds of a [`HandValuation`], and tries each
//! shuffle in every order of hands and suits that the bounds tell apart.

use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::Rng;

/// The counts of `values` that stay the same whichever suit is which.
fn whole_counts(values: &HandValuation) -> [u8; 6] {
    [
        values.hcp,
        values.lhcp,
        values.shcp,
        values.nltc2,
        values.aces,
        values.kings,
    ]
}

/// The counts of `values` in `suit`, which go with its cards to whichever
/// suit they are moved to.  Key cards are one of them although they count
/// the hand's aces too, since the hand's aces stay the same and the suit's
/// king goes with the suit.
fn suit_counts(values: &HandValuation, suit: Suit) -> [u8; 10] {
    [
        values.length[suit],
        values.hcp_in_suit[suit],
        values.hcp_outside_suit[suit],
        values.unprotected_in_suit[suit],
        values.ace_in_suit[suit],
        values.king_in_suit[suit],
        values.queen_in_suit[suit],
        values.first_round_control[suit],
        values.second_round_control[suit],
        values.keycards[suit],
    ]
}

/// Whether each of `counts` lies between those of `min` and `max`.
fn between<const N: usize>(counts: [u8; N], min: [u8; N], max: [u8; N]) -> bool {
    (0..N).all(|k| min[k] <= counts[k] && counts[k] <= max[k])
}

/// How the hand of `values` can fit `bounds` with its suits in any order:
/// for each of its suits, a bit for each suit of the bounds, by the suits'
/// order, that its cards there would fit in; no bits at all if its counts
/// that stay the same whichever suit is which do not fit.  The hand fits
/// with its suits moved by `to` ([`moved`]) when each suit's bit for where
/// it goes is set.
fn fitting(values: &HandValuation, (min, max): &(HandValuation, HandValuation)) -> [u8; 4] {
    if !between(whole_counts(values), whole_counts(min), whole_counts(max)) {
        return [0; 4];
    }
    Suit::ALL.map(|from| {
        let counts = suit_counts(values, from);
        Suit::ALL
            .into_iter()
            .enumerate()
            .filter(|&(_, to)| between(counts, suit_counts(min, to), suit_counts(max, to)))
            .fold(0, |bits, (k, _)| bits | (1 << k))
    })
}

/// `values` with the cards of each suit moved to the suit that `to` gives
/// it, by the suits' order.
fn moved(values: &HandValuation, to: &[usize; 4]) -> HandValuation {
    let mut moved = *values;
    for (from, &to) in Suit::ALL.into_iter().zip(to) {
        let to = Suit::ALL[to];
        moved.length[to] = values.length[from];
        moved.hcp_in_suit[to] = values.hcp_in_suit[from];
        moved.hcp_outside_suit[to] = values.hcp_outside_suit[from];
        moved.unprotected_in_suit[to] = values.unprotected_in_suit[from];
        moved.ace_in_suit[to] = values.ace_in_suit[from];
        moved.king_in_suit[to] = values.king_in_suit[from];
        moved.queen_in_suit[to] = values.queen_in_suit[from];
        moved.first_round_control[to] = values.first_round_control[from];
        moved.second_round_control[to] = values.second_round_control[from];
        moved.keycards[to] = values.keycards[from];
    }
    moved
}

/// The orders of four things, each giving where each thing goes, but only
/// one of those that differ by swapping places that are `alike`: the one
/// that keeps the things that go to them in order.
fn orders(alike: impl Fn(usize, usize) -> bool) -> Vec<[usize; 4]> {
    let mut orders = Vec::new();
    for n in 0..24 {
        let (mut left, mut order) = (vec![0, 1, 2, 3], [0; 4]);
        let mut rest = n;
        for (k, place) in order.iter_mut().enumerate() {
            *place = left.remove(rest % (4 - k));
            rest /= 4 - k;
        }
        if (0..4).all(|i| (i + 1..4).all(|j| !alike(order[i], order[j]) || order[i] < order[j])) {
            orders.push(order);
        }
    }
    orders
}

/// Deals the pack at random, up to `tries` times, to four hands, and hands
/// each deal in which every hand fits its `bounds` to `keep`, which says
/// whether it wants more.  Each deal is tried in every order of its hands
/// and of its suits, which are deals just as likely, so that one shuffle
/// finds as many deals that fit as it can; but of the orders that differ
/// only by swapping hands, or suits, whose bounds are alike, which cannot
/// change whether a deal fits, only one.  Each hand is valued once, and how
/// it could fit each seat in any order of its suits worked out once
/// ([`fitting`]); the seats that fewest hands could fit are looked at first,
/// so that a shuffle, or an order of its suits, that leaves the hardest seat
/// with no hand is dropped at once.  `keep` is handed every deal of a
/// shuffle that fits, even after it has said that it wants no more, and the
/// dealing stops after the shuffle in which it first said so; so it may be
/// handed a few deals more than it wants.  Returns how many deals it tried,
/// each order of each shuffle one, those dropped included.
pub(super) fn deal(
    cards: &mut [Card],
    bounds: &[&(HandValuation, HandValuation); 4],
    tries: usize,
    rng: &mut impl Rng,
    mut keep: impl FnMut(&[HandValuation; 4]) -> bool,
) -> usize {
    debug_assert_eq!(cards.len(), 52);
    let suit_alike = |a: usize, b: usize| {
        let (a, b) = (Suit::ALL[a], Suit::ALL[b]);
        bounds.iter().all(|(min, max)| {
            [min, max]
                .iter()
                .all(|v| suit_counts(v, a) == suit_counts(v, b))
        })
    };
    let (suit_orders, hand_orders) = (orders(suit_alike), orders(|a, b| bounds[a] == bounds[b]));
    let mut tried = 0;
    for _ in 0..tries {
        tried += suit_orders.len() * hand_orders.len();
        let hands = [
            draw(cards, 0, rng),
            draw(cards, 13, rng),
            draw(cards, 26, rng),
            cards[39..]
                .iter()
                .fold(Cards::EMPTY, |hand, &card| hand.insert(card)),
        ];
        let values = hands.map(|hand| hand.values());
        let fits: [[[u8; 4]; 4]; 4] = values.map(|v| bounds.map(|b| fitting(&v, b)));
        // How many hands could fit each seat, in some order of their suits.
        let could = |seat: usize| {
            (0..4)
                .filter(|&hand| fits[hand][seat].iter().all(|&bits| bits != 0))
                .count()
        };
        let mut seats = [0, 1, 2, 3];
        seats.sort_by_key(|&seat| could(seat));
        if could(seats[0]) == 0 {
            continue;
        }
        let mut wants = true;
        'orders: for to in &suit_orders {
            let mut fit = [[false; 4]; 4];
            for &seat in &seats {
                for hand in 0..4 {
                    fit[hand][seat] =
                        (0..4).all(|from| fits[hand][seat][from] & (1 << to[from]) != 0);
                }
                if !(0..4).any(|hand| fit[hand][seat]) {
                    continue 'orders;
                }
            }
            for seat_of in &hand_orders {
                if (0..4).all(|hand| fit[hand][seat_of[hand]]) {
                    let mut seated = [HandValuation::MIN; 4];
                    for hand in 0..4 {
                        seated[seat_of[hand]] = moved(&values[hand], to);
                    }
                    wants &= keep(&seated);
                }
            }
        }
        if !wants {
            break;
        }
    }
    tried
}

/// Deals `cards`, the 39 that one seat does not hold, at random to the other
/// three hands, up to `tries` times, and returns the values of the first
/// hand in each deal in which every hand fits its `bounds`, at most `wanted`
/// of them.  The first hand is drawn first and the second next, each only
/// once the hands before it fit, and the third takes the rest, which keeps
/// the same deals as dealing all three at once, but faster.
pub(super) fn deal_three(
    cards: &mut [Card],
    bounds: [&(HandValuation, HandValuation); 3],
    wanted: usize,
    tries: usize,
    rng: &mut impl Rng,
) -> Vec<HandValuation> {
    debug_assert_eq!(cards.len(), 39);
    let fits =
        |hand: Cards, (min, max): &(HandValuation, HandValuation)| -> Option<HandValuation> {
            let lengths = Suit::ALL.into_iter().all(|suit| {
                (min.length[suit]..=max.length[suit]).contains(&(hand.in_suit(suit).len() as u8))
            });
            lengths
                .then(|| hand.values())
                .filter(|values| values.within(*min, *max))
        };
    let mut firsts = Vec::with_capacity(wanted);
    for _ in 0..tries {
        let Some(first) = fits(draw(cards, 0, rng), bounds[0]) else {
            continue;
        };
        if fits(draw(cards, 13, rng), bounds[1]).is_some()
            && fits(
                cards[26..]
                    .iter()
                    .fold(Cards::EMPTY, |hand, &card| hand.insert(card)),
                bounds[2],
            )
            .is_some()
        {
            firsts.push(first);
            if firsts.len() == wanted {
                break;
            }
        }
    }
    firsts
}

/// The 13 cards from `from` in `cards`, drawn at random from those at `from`
/// and after by the steps of a Fisher-Yates shuffle, which draw at random
/// whatever order the cards are in, so that `cards` need not be put back.
fn draw(cards: &mut [Card], from: usize, rng: &mut impl Rng) -> Cards {
    (from..from + 13).fold(Cards::EMPTY, |hand, k| {
        // Drawn as a u32, which is drawn alike on every platform, as a usize
        // is not, so that the browser's robot deals as the server does.
        cards.swap(k, rng.gen_range(k as u32..cards.len() as u32) as usize);
        hand.insert(cards[k])
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use rand::SeedableRng;

    #[test]
    fn moving_the_suits_moves_every_count() {
        // The counts of a hand with its suits moved are those of the hand
        // with its cards in the other suits.
        let mut rng = rand::rngs::StdRng::seed_from_u64(11);
        let mut cards: Vec<Card> = Cards::ALL.into_iter().collect();
        for _ in 0..200 {
            let hand = draw(&mut cards, 0, &mut rng);
            for to in &orders(|_, _| false) {
                let mut permuted = Cards::EMPTY;
                for card in hand {
                    permuted = permuted
                        .insert(Card::new(Suit::ALL[to[card.suit() as usize]], card.rank()));
                }
                assert_eq!(
                    permuted.values(),
                    moved(&hand.values(), to),
                    "{hand:?} to {to:?}"
                );
            }
        }
    }

    #[test]
    fn fitting_tells_which_orders_of_the_suits_fit() {
        // Bounds that random hands sometimes fit, in some orders of their suits
        // and not others, checked against moving the hand's suits and comparing
        // every count.
        let mut rng = rand::rngs::StdRng::seed_from_u64(7);
        let mut cards: Vec<Card> = Cards::ALL.into_iter().collect();
        let all = orders(|_, _| false);
        let (mut fitted, mut checked) = (0, 0);
        for _ in 0..2000 {
            let values = [0, 13, 26].map(|from| draw(&mut cards, from, &mut rng).values());
            let bounds = (values[1].min(values[2]), values[1].max(values[2]));
            let fit = fitting(&values[0], &bounds);
            for to in &all {
                let shifted = moved(&values[0], to);
                let fits = shifted.within(bounds.0, bounds.1);
                assert_eq!(
                    fits,
                    (0..4).all(|from| fit[from] & (1 << to[from]) != 0),
                    "{:?} in {to:?} against {bounds:?}",
                    values[0]
                );
                fitted += usize::from(fits);
                checked += 1;
            }
        }
        assert!(fitted > 0 && fitted < checked, "{fitted} of {checked} fit");
    }
}
