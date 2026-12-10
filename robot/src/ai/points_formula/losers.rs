//! Quick losers: the tricks that the defenders can cash before the declaring
//! side can stop them, counted exactly from the two hands.  The declaring
//! side cannot take more than the rest, however many points it has, which is
//! what tells a slam that is missing two aces from one that is missing a
//! queen.
//!
//! A slam with more quick losers than it can spare is given no chance: the
//! lesser of the count's answer and this one.  The defence does not always
//! cash them, so the count's slam lines are fitted to the contracts that they
//! leave open, or they would be held against a slam twice.

use bridge_deck::{HandValuation, Suit};

/// How many of the top cards of `suit`, from the ace down to the jack,
/// neither hand holds, before the first that one does.
fn run(a: &HandValuation, b: &HandValuation, suit: Suit) -> u8 {
    let holds = |hand: &HandValuation| {
        let (ace, king, queen) = (hand.ace_in_suit[suit], hand.king_in_suit[suit], hand.queen_in_suit[suit]);
        let jack = hand.hcp_in_suit[suit] - 4 * ace - 3 * king - 2 * queen;
        [ace, king, queen, jack]
    };
    holds(a).into_iter().zip(holds(b)).take_while(|&(a, b)| a + b == 0).count() as u8
}

/// The tricks that the defenders can cash at once against `a` and `b`
/// declaring `strain` (`None` at notrump).  In each suit, the defenders'
/// winners are the top cards that neither hand holds, from the ace down, and
/// one of them has half of the cards that the two hands lack, rounded up, so
/// at least that many rounds can be played before their winners fall
/// together.  At a suit, a side suit's winners also stop when a hand that has
/// trumps runs out of it and can ruff.  At notrump, when the winners outlast
/// both hands, every card of the defenders' after them wins too.
///
/// It takes it that the defenders can get the lead from one to the other as
/// they need, which they cannot always.
pub(crate) fn quick_losers(a: &HandValuation, b: &HandValuation, strain: Option<Suit>) -> usize {
    let losers: usize = Suit::ALL
        .into_iter()
        .map(|suit| {
            let run = run(a, b, suit);
            let (mine, partners) = (a.length[suit], b.length[suit]);
            let half = (13 - mine - partners).div_ceil(2);
            let cashed = match strain {
                Some(trumps) if trumps != suit => {
                    let ruffs = [a, b].into_iter().filter(|hand| hand.length[trumps] > 0).map(|hand| hand.length[suit]).min();
                    run.min(half).min(ruffs.unwrap_or(mine.max(partners)))
                }
                Some(_) => run.min(half),
                None if run > 0 && run >= mine.max(partners) => half,
                None => run.min(half),
            };
            usize::from(cashed)
        })
        .sum();
    losers.min(13)
}

#[cfg(test)]
mod tests;
