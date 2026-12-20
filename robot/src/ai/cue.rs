//! First-round control bids after an uncontested Jacoby 2NT raise.

use super::{Auctions, Convention, Explanation, Forcing};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use display_as::{format_as, HTML};

const MAJORS: [Suit; 2] = [Suit::Hearts, Suit::Spades];
const CUE: &str = "Cue bid";
const SLAM_INTEREST: u8 = 16;

fn jacoby(trumps: Suit) -> String {
    format!("^(P )*1{trumps:?} P 2N P")
}

fn after_cue(trumps: Suit) -> String {
    let sides = if trumps == Suit::Hearts { "CD" } else { "CDH" };
    format!("{} 4[{sides}] P", jacoby(trumps))
}

/// The agreed major when responder is about to answer opener's cue.
pub(super) fn trumps(table: &Convention, history: &[Bid]) -> Option<Suit> {
    let [leading @ .., Bid::Suit(1, trumps), Bid::Pass, Bid::NT(2), Bid::Pass, Bid::Suit(4, side), Bid::Pass] =
        history
    else {
        return None;
    };
    (MAJORS.contains(trumps)
        && side < trumps
        && leading.iter().all(|&bid| bid == Bid::Pass)
        && matches!(
            table.refine(&history[..history.len() - 1]),
            Some(Convention::Simple { the_name: CUE, .. })
        ))
    .then_some(*trumps)
}

impl Convention {
    /// Opener shows the cheapest first-round control below four of trumps.
    /// A direct return to game is available with any hand.
    pub(super) fn add_cue_bids(&mut self, asks: bool) {
        let mut explanation = vec![format!(
            "After an uncontested Jacoby 2NT raise, opener looks for a slam with at least \
             {SLAM_INTEREST} suit high card points in trumps. At the four level, opener \
             bids the cheapest side suit below game in the agreed major in which they \
             hold an ace or a void. A skipped suit below the cue has neither. \
             With no cue to make, opener bids four of the major."
        )];
        let mut reply = String::from("Responder can sign off in four of the agreed major.");
        if asks {
            reply.push_str(
                " The judgement asks with 4NT if asking for aces or key cards in that major \
                 and placing the contract after the answer scores better than signing off.",
            );
        }
        explanation.push(reply);
        self.explain(Explanation::new("Cue bids", explanation));

        for side in [Suit::Clubs, Suit::Diamonds, Suit::Hearts] {
            let mut min = HandValuation::MIN;
            min.first_round_control[side] = 1;
            let mut max = HandValuation::MAX;
            for cheaper in Suit::ALL.into_iter().filter(|&suit| suit < side) {
                max.first_round_control[cheaper] = 0;
            }
            // Suit points are counted in the agreed major, so each major
            // has its own bounds even when the cue shows the same side suit.
            for trumps in MAJORS.into_iter().filter(|&trumps| side < trumps) {
                self.add(Convention::Simple {
                    the_name: CUE,
                    auctions: Auctions::new([format!("{} 4{side:?}$", jacoby(trumps))]).unwrap(),
                    the_description: format_as!(HTML, "first-round control"),
                    max,
                    min: min.with_shcp_in(trumps, SLAM_INTEREST),
                    forcing: Forcing::GameForcing,
                });
            }
        }
        for trumps in MAJORS {
            self.add(Convention::Simple {
                the_name: "Game after Jacoby 2NT",
                auctions: Auctions::new([format!("{} 4{trumps:?}$", jacoby(trumps))]).unwrap(),
                the_description: format_as!(HTML, "To play"),
                max: HandValuation::MAX,
                min: HandValuation::MIN,
                forcing: Forcing::Passable,
            });
            self.add(Convention::Simple {
                the_name: "Pass after a cue bid sign-off",
                auctions: Auctions::new([format!("{} 4{trumps:?} P P$", after_cue(trumps))])
                    .unwrap(),
                the_description: format_as!(HTML, ""),
                max: HandValuation::MAX,
                min: HandValuation::MIN,
                forcing: Forcing::Passable,
            });
        }
    }

    /// Responder's fallback, placed after the judgement's 4NT ask.
    pub(super) fn add_cue_signoffs(&mut self) {
        for trumps in MAJORS {
            self.add(Convention::Simple {
                the_name: "Sign-off after a cue bid",
                auctions: Auctions::new([format!("{} 4{trumps:?}$", after_cue(trumps))]).unwrap(),
                the_description: format_as!(HTML, "To play"),
                max: HandValuation::MAX,
                min: HandValuation::MIN,
                forcing: Forcing::Passable,
            });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::{BiddingSystem, Hand};
    use super::{Convention, CUE};
    use crate::Bid::*;
    use bridge_deck::{Cards, Suit::*};

    #[test]
    fn cue_bids_require_jacoby_and_show_skipped_controls() {
        let diamonds = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(4, Diamonds)];
        let not_a_cue = [
            [
                Suit(1, Hearts),
                Pass,
                Suit(3, Hearts),
                Pass,
                Suit(4, Diamonds),
            ],
            [Suit(1, Hearts), Double, NT(2), Pass, Suit(4, Diamonds)],
            [Suit(1, Hearts), Pass, NT(2), Pass, Suit(4, Spades)],
        ];
        for system in BiddingSystem::ALL {
            let table = system.convention();
            let meaning = table.refine(&diamonds).unwrap();
            let (min, max) = meaning.bounds();
            assert_eq!(min.first_round_control[Diamonds], 1, "{}", system.name());
            assert_eq!(max.first_round_control[Clubs], 0, "{}", system.name());
            for auction in not_a_cue {
                assert!(
                    !matches!(
                        table.refine(&auction),
                        Some(Convention::Simple { the_name: CUE, .. })
                    ),
                    "{}: {auction:?}",
                    system.name()
                );
            }
        }
    }

    #[test]
    fn cue_bid_leaves_game_or_blackwood_in_the_agreed_major() {
        let jacoby = [Suit(1, Hearts), Pass, NT(2), Pass];
        let cue = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(4, Clubs), Pass];
        for system in BiddingSystem::ALL {
            let table = system.convention();
            let bid = |auction, cards: &str| {
                table.bid_for(auction, &Hand::from(cards.parse::<Cards>().unwrap()))
            };

            let opener = "S A32 H AKQ432 D 43 C A2";
            assert_eq!(
                bid(&jacoby[..], opener),
                Suit(4, Clubs),
                "{}",
                system.name()
            );
            // The spade ace is above the heart game. A minimum with the
            // club ace also rebids the game.
            assert_eq!(
                bid(&jacoby[..], "S AKQ H AKQ432 D 43 C 32"),
                Suit(4, Hearts)
            );
            assert_eq!(
                bid(&jacoby[..], "S J32 H AK6432 D 43 C A2"),
                Suit(4, Hearts)
            );

            let weak = "S KQJ H T987 D QJ5 C KJ3";
            assert_eq!(bid(&cue[..], weak), Suit(4, Hearts), "{}", system.name());
            assert!(
                table.refine2(Suit(6, Hearts), &cue).is_none(),
                "{}",
                system.name()
            );
            let signoff = [cue.as_slice(), &[Suit(4, Hearts), Pass]].concat();
            assert_eq!(bid(&signoff, opener), Pass, "{}", system.name());

            assert_eq!(table.situation(&cue).unwrap().asking().unwrap().1, Hearts);
            let strong = "S A54 H AKJ9 D AK5 C QJ3";
            let opposite = "S QJ3 H QT8765 D QJ C AK";
            assert_eq!(
                bid(&jacoby[..], opposite),
                Suit(4, Clubs),
                "{}",
                system.name()
            );
            assert_eq!(bid(&cue[..], strong), NT(4), "{}", system.name());
            let ask = [cue.as_slice(), &[NT(4), Pass]].concat();
            let answer = match system {
                BiddingSystem::Sayc => Suit(5, Diamonds), // One ace.
                BiddingSystem::TwoOverOne | BiddingSystem::Sheets => Suit(5, Clubs), // One key card.
            };
            assert_eq!(bid(&ask, opposite), answer, "{}", system.name());
        }
    }
}
