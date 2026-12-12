//! Quick losers: the tricks that the defenders can cash before the declaring
//! side can stop them, counted exactly from the two hands.  The declaring
//! side cannot take more than the rest, however many points it has, which is
//! what tells a slam that is missing two aces from one that is missing a
//! queen.
//!
//! It is for slams only.  A slam with more quick losers than it can spare is
//! given no chance, and otherwise the count's, by lines fitted to every
//! contract: nothing here is fitted.  A bidder counts them as a player does,
//! from their own hand and what partner has shown
//! ([`fewest_quick_losers`]), and not from hands dealt for partner.

use bridge_deck::{HandValuation, Suit};

/// One hand's cards of a suit, as the quick losers see them: how many, and
/// whether it holds the ace, king, queen and jack.
#[derive(Clone, Copy)]
struct Holding {
    length: u8,
    honours: [bool; 4],
}

impl Holding {
    fn of(hand: &HandValuation, suit: Suit) -> Holding {
        let (ace, king, queen) = (
            hand.ace_in_suit[suit],
            hand.king_in_suit[suit],
            hand.queen_in_suit[suit],
        );
        let jack = hand.hcp_in_suit[suit] - 4 * ace - 3 * king - 2 * queen;
        Holding {
            length: hand.length[suit],
            honours: [ace, king, queen, jack].map(|held| held > 0),
        }
    }
}

/// The tricks that the defenders can cash at once in `suit` against the two
/// hands.  Their winners are the top cards that neither hand holds, from the
/// ace down to the jack, and one of them has half of the cards that the two
/// hands lack, rounded up, so at least that many rounds can be played before
/// their winners fall together.  At a suit, a side suit's winners also stop
/// when a hand that has trumps (`trumped`) runs out of it and can ruff.  At
/// notrump, when the winners outlast both hands, every card of the
/// defenders' after them wins too.
fn cashed(a: Holding, b: Holding, trumped: [bool; 2], strain: Option<Suit>, suit: Suit) -> u8 {
    let run = a
        .honours
        .into_iter()
        .zip(b.honours)
        .take_while(|&(a, b)| !a && !b)
        .count() as u8;
    let half = (13 - a.length - b.length).div_ceil(2);
    match strain {
        Some(trumps) if trumps != suit => {
            let ruffs = [a, b]
                .into_iter()
                .zip(trumped)
                .filter(|&(_, trumped)| trumped)
                .map(|(hand, _)| hand.length)
                .min();
            run.min(half).min(ruffs.unwrap_or(a.length.max(b.length)))
        }
        None if run > 0 && run >= a.length.max(b.length) => half,
        _ => run.min(half),
    }
}

/// The tricks that the defenders can cash at once against `a` and `b`
/// declaring `strain` (`None` at notrump).
///
/// It takes it that the defenders can get the lead from one to the other as
/// they need, which they cannot always.
pub(crate) fn quick_losers(a: &HandValuation, b: &HandValuation, strain: Option<Suit>) -> usize {
    let trumped = [a, b].map(|hand| strain.is_some_and(|trumps| hand.length[trumps] > 0));
    let losers: usize = Suit::ALL
        .into_iter()
        .map(|suit| {
            usize::from(cashed(
                Holding::of(a, suit),
                Holding::of(b, suit),
                trumped,
                strain,
                suit,
            ))
        })
        .sum();
    losers.min(13)
}

/// The fewest cards of `suit` that the defenders can cash against `mine` and
/// any holding of partner's within the bounds that speak of that suit, with
/// partner holding the ace or not and the king or not (indexed `[ace][king]`);
/// `None` where partner cannot.
fn fewest_cashed(
    mine: &HandValuation,
    min: &HandValuation,
    max: &HandValuation,
    strain: Option<Suit>,
    suit: Suit,
) -> [[Option<u8>; 2]; 2] {
    let me = Holding::of(mine, suit);
    let trumped = strain.map_or([false; 2], |trumps| {
        [mine.length[trumps] > 0, max.length[trumps] > 0]
    });
    let within = |value: u8, lo: u8, hi: u8| lo <= value && value <= hi;
    let mut fewest = [[None::<u8>; 2]; 2];
    for honours in 0..16u8 {
        let held: [bool; 4] = std::array::from_fn(|i| honours & (1 << i) != 0);
        if held
            .into_iter()
            .zip(me.honours)
            .any(|(theirs, mine)| theirs && mine)
        {
            continue;
        }
        let [ace, king, queen, jack] = held.map(u8::from);
        let points = 4 * ace + 3 * king + 2 * queen + jack;
        if !(within(ace, min.ace_in_suit[suit], max.ace_in_suit[suit])
            && within(king, min.king_in_suit[suit], max.king_in_suit[suit])
            && within(queen, min.queen_in_suit[suit], max.queen_in_suit[suit])
            && within(points, min.hcp_in_suit[suit], max.hcp_in_suit[suit]))
        {
            continue;
        }
        let shortest = min.length[suit].max(ace + king + queen + jack);
        // The defenders have every top card that neither hand holds.
        let missing = 4 - me
            .honours
            .into_iter()
            .chain(held)
            .filter(|&held| held)
            .count() as u8;
        let Some(room) = 13u8.checked_sub(me.length + missing) else {
            continue;
        };
        // Partner is taken to have a card of the suit, unless a void has
        // been shown, or first-round control, which may be one.
        let may_be_void = max.length[suit] == 0 || min.first_round_control[suit] > 0;
        let shortest = if may_be_void {
            shortest
        } else {
            shortest.max(room.min(1))
        };
        for length in shortest..=max.length[suit].min(room) {
            let first = u8::from(ace == 1 || length == 0);
            let second = u8::from(ace == 1 || king == 1 || length <= 1);
            if within(
                first,
                min.first_round_control[suit],
                max.first_round_control[suit],
            ) && within(
                second,
                min.second_round_control[suit],
                max.second_round_control[suit],
            ) {
                let losers = cashed(
                    me,
                    Holding {
                        length,
                        honours: held,
                    },
                    trumped,
                    strain,
                    suit,
                );
                let best = &mut fewest[usize::from(ace)][usize::from(king)];
                *best = Some(best.map_or(losers, |best| best.min(losers)));
            }
        }
    }
    fewest
}

/// The fewest quick losers against `mine` and any hand of partner's between
/// `min` and `max`, as a player counts them from what partner has shown;
/// `None` if partner can hold no such hand.
///
/// Each suit is taken at its best for us, and one pass over the suits holds
/// them to partner's totals of aces, kings and key cards.  Every other bound
/// across suits, such as partner's points or thirteen cards, is let go, which
/// can only make the answer smaller.  When partner has shown one thing or
/// another, such as none or all four aces, ask of each and take the least:
/// holding an ace, four is impossible, and holding none, four is the least.
///
/// Partner is taken to have no void that has not been shown, as a player
/// does.  So a splinter, or a suit where partner has shown too few points for
/// the ace, is a quick loser when we lack its ace and cannot ruff it
/// ourselves.  A surprise void then keeps us out of a slam that would have
/// made.
pub(crate) fn fewest_quick_losers(
    mine: &HandValuation,
    min: &HandValuation,
    max: &HandValuation,
    strain: Option<Suit>,
) -> Option<usize> {
    let suits = Suit::ALL.map(|suit| fewest_cashed(mine, min, max, strain, suit));
    let within =
        |value: usize, lo: u8, hi: u8| usize::from(lo) <= value && value <= usize::from(hi);
    // Two bits for each suit: whether partner has its ace, and its king.
    (0..256usize)
        .filter_map(|choice| {
            let ace = |i: usize| (choice >> (2 * i)) & 1;
            let king = |i: usize| (choice >> (2 * i + 1)) & 1;
            let aces: usize = (0..4).map(ace).sum();
            let kings: usize = (0..4).map(king).sum();
            let keycards = Suit::ALL
                .into_iter()
                .enumerate()
                .all(|(i, suit)| within(aces + king(i), min.keycards[suit], max.keycards[suit]));
            if !(keycards
                && within(aces, min.aces, max.aces)
                && within(kings, min.kings, max.kings))
            {
                return None;
            }
            let losers: Option<usize> = suits
                .iter()
                .enumerate()
                .map(|(i, suit)| suit[ace(i)][king(i)].map(usize::from))
                .sum();
            losers.map(|losers| losers.min(13))
        })
        .min()
}

#[cfg(test)]
mod tests;
