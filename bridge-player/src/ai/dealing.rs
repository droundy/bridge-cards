//! Dealing the pack to four hands that each fit given bounds: the dealer of
//! the competitive judgement ([`super::compete`]).  It knows nothing of
//! bidding, only of the bounds of a [`HandValuation`], and tries each
//! shuffle in every order of hands and suits that the bounds tell apart.

use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::Rng;

/// The counts of `values` that stay the same whichever suit is which.
fn whole_counts(values: &HandValuation) -> [u8; 6] {
    [values.hcp, values.lhcp, values.shcp2, values.nltc2, values.aces, values.kings]
}

/// The counts of `values` in `suit`, which go with its cards to whichever
/// suit they are moved to.  Key cards are one of them although they count
/// the hand's aces too, since the hand's aces stay the same and the suit's
/// king goes with the suit.
fn suit_counts(values: &HandValuation, suit: Suit) -> [u8; 11] {
    [
        values.length[suit],
        values.shcp_in[suit],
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
        Suit::ALL.into_iter().enumerate().filter(|&(_, to)| between(counts, suit_counts(min, to), suit_counts(max, to))).fold(0, |bits, (k, _)| bits | (1 << k))
    })
}

/// `values` with the cards of each suit moved to the suit that `to` gives
/// it, by the suits' order.
fn moved(values: &HandValuation, to: &[usize; 4]) -> HandValuation {
    let mut moved = *values;
    for (from, &to) in Suit::ALL.into_iter().zip(to) {
        let to = Suit::ALL[to];
        moved.length[to] = values.length[from];
        moved.shcp_in[to] = values.shcp_in[from];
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
pub(super) fn deal(cards: &mut [Card], bounds: &[&(HandValuation, HandValuation); 4], tries: usize, rng: &mut impl Rng, mut keep: impl FnMut(&[HandValuation; 4]) -> bool) -> usize {
    debug_assert_eq!(cards.len(), 52);
    let suit_alike = |a: usize, b: usize| {
        let (a, b) = (Suit::ALL[a], Suit::ALL[b]);
        bounds.iter().all(|(min, max)| [min, max].iter().all(|v| suit_counts(v, a) == suit_counts(v, b)))
    };
    let (suit_orders, hand_orders) = (orders(suit_alike), orders(|a, b| bounds[a] == bounds[b]));
    let mut tried = 0;
    for _ in 0..tries {
        tried += suit_orders.len() * hand_orders.len();
        let hands = [draw(cards, 0, rng), draw(cards, 13, rng), draw(cards, 26, rng), cards[39..].iter().fold(Cards::EMPTY, |hand, &card| hand.insert(card))];
        let values = hands.map(|hand| hand.values());
        let fits: [[[u8; 4]; 4]; 4] = values.map(|v| bounds.map(|b| fitting(&v, b)));
        // How many hands could fit each seat, in some order of their suits.
        let could = |seat: usize| (0..4).filter(|&hand| fits[hand][seat].iter().all(|&bits| bits != 0)).count();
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
                    fit[hand][seat] = (0..4).all(|from| fits[hand][seat][from] & (1 << to[from]) != 0);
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
pub(super) fn deal_three(cards: &mut [Card], bounds: [&(HandValuation, HandValuation); 3], wanted: usize, tries: usize, rng: &mut impl Rng) -> Vec<HandValuation> {
    debug_assert_eq!(cards.len(), 39);
    let mut firsts = Vec::with_capacity(wanted);
    for _ in 0..tries {
        let Some(first) = fits(draw(cards, 0, rng), bounds[0]) else { continue };
        if the_rest_fit(cards, 13, [bounds[1], bounds[2]], rng) {
            firsts.push(first);
            if firsts.len() == wanted {
                break;
            }
        }
    }
    firsts
}

/// Whether the other two hands fit their `bounds` when the second is drawn
/// from `cards` at `from` ([`draw`]) and the third takes the 13 after it.
fn the_rest_fit(cards: &mut [Card], from: usize, bounds: [&(HandValuation, HandValuation); 2], rng: &mut impl Rng) -> bool {
    fits(draw(cards, from, rng), bounds[0]).is_some() && fits(cards[from + 13..].iter().fold(Cards::EMPTY, |hand, &card| hand.insert(card)), bounds[1]).is_some()
}

/// The values of `hand` if it fits the bounds `(min, max)`.
fn fits(hand: Cards, (min, max): &(HandValuation, HandValuation)) -> Option<HandValuation> {
    let lengths = Suit::ALL.into_iter().all(|suit| (min.length[suit]..=max.length[suit]).contains(&(hand.in_suit(suit).len() as u8)));
    lengths.then(|| hand.values()).filter(|values| values.within(*min, *max))
}

/// A holding in a suit for [`deal_three_by_suits`]: which of the suit's
/// honours it has (a bit for each), its length and its points, and how many
/// hands have it.
type Holding = (u8, usize, usize, f64);

/// [`deal_three`] for a first hand that few deals give, such as a strong
/// notrump opposite a seat of some strength, or two five-card suits: the
/// first hand is drawn at random from those that fit its bounds on the
/// length of each suit and on its high-card points, each as likely, and then
/// the rest of its bounds and the other two hands' are checked as in
/// [`deal_three`].  So it deals the same hands as [`deal_three`], each as
/// likely, but finds far more of them where they are rare.
///
/// The first hand is drawn suit by suit.  Of each suit's cards, which of its
/// honours (aces to jacks) the hand holds and how many cards fix both its
/// length and its points there, and the number of hands with them is the
/// number of ways to choose its other cards from the suit's spot cards.  So
/// the hands with each total of cards and of points, over the suits so far,
/// can be counted one suit at a time (`counted`), and a hand drawn from the
/// last suit back, each suit's holding as likely as the hands that it leaves
/// for the suits before it.
pub(super) fn deal_three_by_suits(cards: &[Card], bounds: [&(HandValuation, HandValuation); 3], wanted: usize, tries: usize, rng: &mut impl Rng) -> Vec<HandValuation> {
    debug_assert_eq!(cards.len(), 39);
    const POINTS: usize = 41;
    let (min, max) = bounds[0];
    // Each suit's honours and spot cards, and its holdings: the honours
    // held (a bit for each), the length, the points, and how many hands.
    let suits: Vec<(Vec<Card>, Vec<Card>, Vec<Holding>)> = Suit::ALL
        .into_iter()
        .map(|suit| {
            let (honours, spots): (Vec<Card>, Vec<Card>) = cards.iter().filter(|card| card.suit() == suit).partition(|card| card.rank() >= 11);
            let mut holdings = Vec::new();
            for set in 0..1u8 << honours.len() {
                let held = set.count_ones() as usize;
                let points: usize = honours.iter().enumerate().filter(|&(i, _)| set & 1 << i != 0).map(|(_, card)| usize::from(card.rank() - 10)).sum();
                for length in held.max(usize::from(min.length[suit]))..=(held + spots.len()).min(usize::from(max.length[suit])) {
                    holdings.push((set, length, points, choose(spots.len(), length - held)));
                }
            }
            (honours, spots, holdings)
        })
        .collect();
    // `counted[k][c][p]`: the hands of the first `k` suits with `c` cards
    // and `p` points.
    let mut counted = vec![vec![[0.0f64; POINTS]; 14]; 5];
    counted[0][0][0] = 1.0;
    for (k, (_, _, holdings)) in suits.iter().enumerate() {
        for c in 0..14 {
            for p in 0..POINTS {
                let before = counted[k][c][p];
                if before == 0.0 {
                    continue;
                }
                for &(_, length, points, ways) in holdings {
                    if c + length <= 13 && p + points < POINTS {
                        counted[k + 1][c + length][p + points] += before * ways;
                    }
                }
            }
        }
    }
    let ends: Vec<(usize, f64)> = (usize::from(min.hcp)..=usize::from(max.hcp).min(POINTS - 1)).map(|p| (p, counted[4][13][p])).filter(|&(_, n)| n > 0.0).collect();
    let mut firsts = Vec::with_capacity(wanted);
    if ends.is_empty() {
        return firsts;
    }
    // Picks one of `items` with chances in proportion to `weight`.
    fn pick<T: Copy>(items: impl Iterator<Item = (T, f64)> + Clone, rng: &mut impl Rng) -> T {
        let total: f64 = items.clone().map(|(_, w)| w).sum();
        let mut drawn = rng.gen::<f64>() * total;
        let mut last = None;
        for (item, weight) in items {
            if weight > 0.0 {
                if drawn < weight {
                    return item;
                }
                drawn -= weight;
                last = Some(item);
            }
        }
        last.expect("something to pick")
    }
    let mut spots: Vec<Vec<Card>> = suits.iter().map(|(_, spots, _)| spots.clone()).collect();
    let mut rest: Vec<Card> = Vec::with_capacity(26);
    for _ in 0..tries {
        let (mut c, mut p) = (13, pick(ends.iter().map(|&(p, n)| (p, n)), rng));
        let mut first = Cards::EMPTY;
        rest.clear();
        for k in (0..4).rev() {
            let (honours, _, holdings) = &suits[k];
            let options = holdings.iter().map(|&(set, length, points, ways)| {
                let before = if length <= c && points <= p { counted[k][c - length][p - points] } else { 0.0 };
                ((set, length, points), ways * before)
            });
            let (set, length, points) = pick(options, rng);
            (c, p) = (c - length, p - points);
            for (i, &card) in honours.iter().enumerate() {
                if set & 1 << i != 0 {
                    first = first.insert(card);
                } else {
                    rest.push(card);
                }
            }
            let spots = &mut spots[k];
            let small = length - set.count_ones() as usize;
            first += draw_n(spots, 0, small, rng);
            rest.extend_from_slice(&spots[small..]);
        }
        let Some(values) = fits(first, bounds[0]) else { continue };
        if the_rest_fit(&mut rest, 0, [bounds[1], bounds[2]], rng) {
            firsts.push(values);
            if firsts.len() == wanted {
                break;
            }
        }
    }
    firsts
}

/// The number of ways to choose `k` of `n` things.
fn choose(n: usize, k: usize) -> f64 {
    (0..k).fold(1.0, |ways, i| ways * (n - i) as f64 / (i + 1) as f64)
}

/// The 13 cards from `from` in `cards`, drawn at random ([`draw_n`]).
fn draw(cards: &mut [Card], from: usize, rng: &mut impl Rng) -> Cards {
    draw_n(cards, from, 13, rng)
}

/// The `n` cards from `from` in `cards`, drawn at random from those at
/// `from` and after by the steps of a Fisher-Yates shuffle, which draw at
/// random whatever order the cards are in, so that `cards` need not be put
/// back.
fn draw_n(cards: &mut [Card], from: usize, n: usize, rng: &mut impl Rng) -> Cards {
    (from..from + n).fold(Cards::EMPTY, |hand, k| {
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
                    permuted = permuted.insert(Card::new(Suit::ALL[to[card.suit() as usize]], card.rank()));
                }
                assert_eq!(permuted.values(), moved(&hand.values(), to), "{hand:?} to {to:?}");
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
                assert_eq!(fits, (0..4).all(|from| fit[from] & (1 << to[from]) != 0), "{:?} in {to:?} against {bounds:?}", values[0]);
                fitted += usize::from(fits);
                checked += 1;
            }
        }
        assert!(fitted > 0 && fitted < checked, "{fitted} of {checked} fit");
    }

    /// Dealing suit by suit deals the same hands as dealing at random, each
    /// as likely: their mean points and lengths agree within their errors,
    /// and every hand fits its bounds.  The bounds (a hand of 15–17 with
    /// four or more spades opposite one of 14) are common enough for both.
    #[test]
    fn dealing_suit_by_suit_deals_the_same_hands() {
        let mut rng = rand::rngs::StdRng::seed_from_u64(7);
        let mine: Cards = "S A2 H KQ32 D J432 C K32".parse().unwrap();
        let mut cards: Vec<Card> = (Cards::ALL - mine).into_iter().collect();
        let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
        (min.hcp, max.hcp, min.length[Suit::Spades]) = (15, 17, 4);
        let first = (min, max);
        let any = (HandValuation::MIN, HandValuation::MAX);
        let wanted = 4000;
        let random = deal_three(&mut cards, [&first, &any, &any], wanted, 1_000_000, &mut rng);
        let by_suits = deal_three_by_suits(&cards, [&first, &any, &any], wanted, 1_000_000, &mut rng);
        assert_eq!((random.len(), by_suits.len()), (wanted, wanted));
        assert!(by_suits.iter().all(|hand| hand.within(min, max)));
        let counts: [fn(&HandValuation) -> f64; 4] = [|h| f64::from(h.hcp), |h| f64::from(h.length[Suit::Spades]), |h| f64::from(h.length[Suit::Clubs]), |h| f64::from(h.aces)];
        for (i, count) in counts.iter().enumerate() {
            let stats = |hands: &[HandValuation]| {
                let n = hands.len() as f64;
                let mean = hands.iter().map(count).sum::<f64>() / n;
                let variance = hands.iter().map(|h| (count(h) - mean).powi(2)).sum::<f64>() / n;
                (mean, variance / n)
            };
            let ((a, va), (b, vb)) = (stats(&random), stats(&by_suits));
            assert!((a - b).abs() < 4.0 * (va + vb).sqrt(), "count {i}: {a} at random, {b} suit by suit");
        }
    }
}
