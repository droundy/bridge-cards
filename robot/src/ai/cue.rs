//! First-round control bids after uncontested raises of a suit opening.

use super::datagen::game_in;
use super::{Auctions, Convention, Explanation, Forcing};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use display_as::{format_as, HTML};
use wording::Text;

const CUE: &str = "Cue bid";
const RETURN: &str = "Return cue";
const SLAM: &str = "Slam after a cue bid";
const PASS: &str = "Pass after the cue auction";
const SLAM_INTEREST: u8 = 16;

pub(super) fn is_minor(suit: Suit) -> bool {
    matches!(suit, Suit::Clubs | Suit::Diamonds)
}

/// How this system raises a minor.
#[derive(Clone, Copy)]
pub(super) enum MinorRaises {
    Natural,
    Inverted,
}

#[derive(Clone, Copy)]
enum Raise {
    Natural,
    Inverted,
    Jacoby,
}

impl Raise {
    /// Fewest trumps opener needs once the raise's minimum is known.
    fn opener_trumps(self, trumps: Suit) -> u8 {
        match (self, trumps) {
            (Raise::Natural, Suit::Clubs) => 3, // The raise promises five.
            (_, Suit::Clubs | Suit::Diamonds) => 4, // The raise promises four.
            _ => 0, // A one-major opening and raise have already shown a fit.
        }
    }
}

fn starts(minors: MinorRaises) -> [(Suit, Raise); 6] {
    use Suit::*;
    let minor = match minors {
        MinorRaises::Natural => Raise::Natural,
        MinorRaises::Inverted => Raise::Inverted,
    };
    [
        (Clubs, minor),
        (Diamonds, minor),
        (Hearts, Raise::Natural),
        (Hearts, Raise::Jacoby),
        (Spades, Raise::Natural),
        (Spades, Raise::Jacoby),
    ]
}

fn cue_start(trumps: Suit, raise: Raise) -> String {
    let raise = match raise {
        Raise::Jacoby => "2N".to_owned(),
        Raise::Natural => format!("[23]{trumps:?}"),
        Raise::Inverted => format!("2{trumps:?}"),
    };
    format!("^(P )*1{trumps:?} P {raise} P")
}

/// The side suits in the order they can be shown. Jacoby 2NT leaves the
/// three level free. Over a natural raise, keep the lower game tries and
/// use 3S for the spade control below four of hearts.
fn calls(trumps: Suit, jacoby: bool) -> [(Bid, Suit); 3] {
    use Suit::*;
    let level = if jacoby { 3 } else { 4 };
    match trumps {
        Clubs => [
            (Bid::Suit(4, Diamonds), Diamonds),
            (Bid::Suit(4, Hearts), Hearts),
            (Bid::Suit(4, Spades), Spades),
        ],
        Diamonds => [
            (Bid::Suit(4, Clubs), Clubs),
            (Bid::Suit(4, Hearts), Hearts),
            (Bid::Suit(4, Spades), Spades),
        ],
        Hearts if !jacoby => [
            (Bid::Suit(3, Spades), Spades),
            (Bid::Suit(4, Clubs), Clubs),
            (Bid::Suit(4, Diamonds), Diamonds),
        ],
        Hearts | Spades => {
            let side = if trumps == Hearts { Spades } else { Hearts };
            [
                (Bid::Suit(level, Clubs), Clubs),
                (Bid::Suit(level, Diamonds), Diamonds),
                (Bid::Suit(level, side), side),
            ]
        }
    }
}

/// The controls established so far and the ones the last bidder denied.
/// A return confirms that the other hand covers all those denials.
#[derive(Clone, Copy, Debug)]
pub(super) struct Exchange {
    pub(super) trumps: Suit,
    calls: [(Bid, Suit); 3],
    next: usize,
    shown: [bool; 3],
    skipped: [bool; 3],
}

impl Exchange {
    fn new(trumps: Suit, jacoby: bool) -> Self {
        Self {
            trumps,
            calls: calls(trumps, jacoby),
            next: 0,
            shown: [false; 3],
            skipped: [false; 3],
        }
    }

    fn advance(mut self, index: usize) -> Self {
        for i in 0..3 {
            self.shown[i] |= self.skipped[i] || i == index;
            self.skipped[i] = (self.next..index).contains(&i);
        }
        self.next = index + 1;
        self
    }

    fn cue_bounds(self, index: usize) -> (HandValuation, HandValuation) {
        let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
        for (i, &(_, suit)) in self.calls.iter().enumerate() {
            if self.skipped[i] || i == index {
                min.first_round_control[suit] = 1;
            }
            if (self.next..index).contains(&i) {
                max.first_round_control[suit] = 0;
            }
        }
        (min, max)
    }

    fn unshown(self) -> impl Iterator<Item = Suit> {
        self.calls
            .into_iter()
            .zip(self.shown)
            .filter_map(|((_, suit), shown)| (!shown).then_some(suit))
    }

    /// What an asker or slam bidder must cover personally.
    pub(super) fn require_unshown(self, bounds: &mut HandValuation) {
        for suit in self.unshown() {
            bounds.first_round_control[suit] = 1;
        }
    }

    pub(super) fn covers_unshown(self, hand: &HandValuation) -> bool {
        self.unshown()
            .all(|suit| hand.first_round_control[suit] == 1)
    }

    /// Signing off denies the last unshown control when its cue is still
    /// available. A hand that holds it can ask, bid slam or show the cue.
    fn signoff_max(self) -> HandValuation {
        let mut max = HandValuation::MAX;
        let mut unshown = self.unshown();
        if let (Some(suit), None) = (unshown.next(), unshown.next()) {
            if self.calls[self.next..]
                .iter()
                .any(|&(_, side)| side == suit)
            {
                max.first_round_control[suit] = 0;
            }
        }
        max
    }
}

/// An undoubled single or limit raise of a major, with the raise the last call.
pub(super) fn natural_raise(bids: &[Bid]) -> Option<Suit> {
    let [leading @ .., Bid::Suit(1, trumps), Bid::Pass, Bid::Suit(2 | 3, raised)] = bids else {
        return None;
    };
    (trumps == raised && !is_minor(*trumps) && leading.iter().all(|&b| b == Bid::Pass))
        .then_some(*trumps)
}

fn start(history: &[Bid]) -> Option<(Exchange, &[Bid])> {
    if history.len() > 13 {
        return None;
    }
    let first = history.iter().position(|&bid| bid != Bid::Pass)?;
    let [Bid::Suit(1, trumps), Bid::Pass, raise, Bid::Pass, rest @ ..] = &history[first..] else {
        return None;
    };
    let jacoby = *raise == Bid::NT(2);
    ((jacoby && !is_minor(*trumps)) || matches!(raise, Bid::Suit(2 | 3, suit) if suit == trumps))
        .then(|| (Exchange::new(*trumps, jacoby), rest))
}

/// The suit to evaluate before opener starts the exchange.
pub(super) fn starting_fit(history: &[Bid]) -> Option<Suit> {
    let (state, rest) = start(history)?;
    rest.is_empty().then_some(state.trumps)
}

/// The active control exchange after one or more cues and a pass.
pub(super) fn active(table: &Convention, history: &[Bid]) -> Option<Exchange> {
    let (mut state, mut rest) = start(history)?;
    if rest.is_empty() {
        return None;
    }
    while let [call, Bid::Pass, more @ ..] = rest {
        let index = state.calls.iter().position(|&(cue, _)| cue == *call)?;
        if index < state.next {
            return None;
        }
        state = state.advance(index);
        rest = more;
    }
    (rest.is_empty()
        && table
            .refine(&history[..history.len() - 1])
            .is_some_and(|bid| bid.is_cue()))
    .then_some(state)
}

/// Each possible prefix of the exchange, excluding the auction before the
/// first cue. There are only three controls, each of which can be bid once.
fn replies(trumps: Suit, raise: Raise) -> Vec<(String, Exchange)> {
    fn extend(prefix: &str, state: Exchange, out: &mut Vec<(String, Exchange)>) {
        for index in state.next..3 {
            let call = super::bids_string(&[state.calls[index].0]);
            let next = format!("{prefix} {} P", call.trim());
            let advanced = state.advance(index);
            extend(&next, advanced, out);
            out.push((next, advanced));
        }
    }
    let mut out = Vec::new();
    extend(
        &cue_start(trumps, raise),
        Exchange::new(trumps, matches!(raise, Raise::Jacoby)),
        &mut out,
    );
    out
}

impl Convention {
    pub(super) fn is_cue(&self) -> bool {
        matches!(
            self,
            Convention::Simple {
                the_name: CUE | RETURN,
                ..
            }
        )
    }

    pub(super) fn is_judged_cue_slam(&self) -> bool {
        matches!(self, Convention::Judged { the_name: SLAM, .. })
    }

    pub(super) fn is_cue_pass(&self) -> bool {
        matches!(self, Convention::Simple { the_name: PASS, .. })
    }

    /// The slam in the agreed suit comes before the sign-off.
    pub(super) fn add_judged_cue_slams(
        &mut self,
        ask: Option<super::compete::asking::Scheme>,
        minors: MinorRaises,
    ) {
        let auctions = starts(minors).into_iter().flat_map(|(trumps, raise)| {
            replies(trumps, raise)
                .into_iter()
                .map(move |(prefix, _)| format!("{prefix} 6{trumps:?}$"))
        });
        self.add(Convention::Judged {
            the_name: SLAM,
            auctions: Auctions::new(auctions).unwrap(),
            caution: super::compete::CAUTION,
            told: false,
            ask,
        });
    }

    /// Opener shows the cheapest first-round control below game in trumps.
    /// Over Jacoby 2NT a direct return to game is available with any hand.
    pub(super) fn add_cue_bids(&mut self, asks: bool, minors: MinorRaises) {
        let mut explanation = vec![
            Text::from(format!(
                "After an uncontested raise, opener can cue with {SLAM_INTEREST}+ suit \
             high card points in trumps, a game worth bidding and a plausible slam if partner \
             covers the missing controls. Cues show an ace or a void. Over Jacoby 2NT they \
             start at the three level. Over natural raises they start at the four level, with"
            )) + Bid::Suit(3, Suit::Spades)
                + "below four of"
                + Suit::Hearts
                + ".",
        ];
        let mut reply = Text::from(
            "A return cue covers partner's skipped suits and shows its own suit. Skipping \
             denies control. Signing off in game denies a lone unshown control \
             that can still be cued. Either hand can bid slam when every side control is \
             accounted for. Partner passes the sign-off or slam.",
        );
        if asks {
            reply += "With the side controls accounted for, the judgement can ask for \
                 aces or key cards with 4NT.";
        }
        explanation.push(reply);
        explanation.push(
            Text::from(
                "A cue with a minor fit promises at least eight trumps. Compare five of \
                 the minor with 3NT first. After",
            ) + Bid::Suit(1, Suit::Clubs)
                + "–"
                + Bid::Suit(2, Suit::Clubs)
                + ","
                + Bid::Suit(4, Suit::Diamonds)
                + "shows control and"
                + Bid::Suit(5, Suit::Clubs)
                + "signs off.",
        );
        self.explain(Explanation::new("Cue bids", explanation));

        for (trumps, raise) in starts(minors) {
            let jacoby = matches!(raise, Raise::Jacoby);
            let state = Exchange::new(trumps, jacoby);
            for (index, &(call, _)) in state.calls.iter().enumerate() {
                let (mut min, max) = state.cue_bounds(index);
                min.length[trumps] = raise.opener_trumps(trumps);
                self.add_control_cue(
                    CUE,
                    &cue_start(trumps, raise),
                    call,
                    min.with_shcp_in(trumps, SLAM_INTEREST),
                    max,
                );
            }
            let game = game_in(Some(trumps)).level().unwrap();
            for (prefix, _) in replies(trumps, raise) {
                self.add(Convention::Simple {
                    the_name: PASS,
                    auctions: Auctions::new([format!("{prefix} [{game}6]{trumps:?} P P$")])
                        .unwrap(),
                    the_description: format_as!(HTML, ""),
                    max: HandValuation::MAX,
                    min: HandValuation::MIN,
                    forcing: Forcing::Passable,
                });
            }
            if jacoby {
                self.add(Convention::Simple {
                    the_name: "Game after Jacoby 2NT",
                    auctions: Auctions::new([format!("{} 4{trumps:?}$", cue_start(trumps, raise))])
                        .unwrap(),
                    the_description: format_as!(HTML, "To play"),
                    max: HandValuation::MAX,
                    min: HandValuation::MIN,
                    forcing: Forcing::Passable,
                });
            }
        }
    }

    fn add_control_cue(
        &mut self,
        name: &'static str,
        prefix: &str,
        call: Bid,
        min: HandValuation,
        max: HandValuation,
    ) {
        let bid = super::bids_string(&[call]);
        self.add(Convention::Simple {
            the_name: name,
            auctions: Auctions::new([format!("{prefix} {}$", bid.trim())]).unwrap(),
            the_description: format_as!(HTML, ""),
            max,
            min,
            forcing: Forcing::GameForcing,
        });
    }

    /// Return cues and sign-offs, after the judgement can ask or bid slam.
    pub(super) fn add_cue_replies(&mut self, minors: MinorRaises) {
        for (trumps, raise) in starts(minors) {
            let game = game_in(Some(trumps)).level().unwrap();
            for (prefix, state) in replies(trumps, raise) {
                for index in state.next..3 {
                    let (min, max) = state.cue_bounds(index);
                    self.add_control_cue(RETURN, &prefix, state.calls[index].0, min, max);
                }
                self.add(Convention::Simple {
                    the_name: "Sign-off after a cue bid",
                    auctions: Auctions::new([format!("{prefix} {game}{trumps:?}$")]).unwrap(),
                    the_description: format_as!(HTML, "To play"),
                    max: state.signoff_max(),
                    min: HandValuation::MIN,
                    forcing: Forcing::Passable,
                });
            }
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
    fn cue_bids_after_minor_raises_show_a_fit_and_sign_off_in_five() {
        for system in BiddingSystem::ALL {
            let table = system.convention();
            for (trumps, side, cards) in [
                (Clubs, Diamonds, "S A32 H A32 C AKQJ432"),
                (Diamonds, Clubs, "S A32 H A32 D AKQJ432"),
            ] {
                let raise = [Suit(1, trumps), Pass, Suit(2, trumps), Pass];
                let opener = Hand::from(cards.parse::<Cards>().unwrap());
                assert_eq!(
                    table.bid_for(&[], &opener),
                    Suit(1, trumps),
                    "{}",
                    system.name()
                );
                let cue = Suit(4, side);
                assert_eq!(
                    table.bid_for(&raise, &opener),
                    cue,
                    "{} {trumps:?}",
                    system.name()
                );
                assert_eq!(
                    table.matcher(&raise).bid_for(&opener),
                    cue,
                    "{} {trumps:?}",
                    system.name()
                );

                let (min, _) = table.refine2(cue, &raise).unwrap().bounds();
                let (support, _) = table.refine(&raise[..3]).unwrap().bounds();
                assert_eq!(min.length[trumps] + support.length[trumps], 8);
                assert_eq!(min.first_round_control[side], 1);
                if system != BiddingSystem::Sheets {
                    let limit = [Suit(1, trumps), Pass, Suit(3, trumps), Pass];
                    assert!(table.refine2(cue, &limit).unwrap().is_cue());
                }

                let first = [raise.as_slice(), &[cue, Pass]].concat();
                let returned = [first.as_slice(), &[Suit(4, Hearts), Pass]].concat();
                let (min, _) = table.refine2(Suit(4, Hearts), &first).unwrap().bounds();
                assert_eq!(min.first_round_control[Hearts], 1);
                let (_, max) = table.refine2(Suit(5, trumps), &returned).unwrap().bounds();
                assert_eq!(max.first_round_control[Spades], 0);
                let situation = table.situation(&returned).unwrap();
                assert_eq!(situation.asking().unwrap().1, trumps);
                assert_eq!(situation.cue_signoff(), Some(Suit(5, trumps)));
            }
        }
    }

    #[test]
    fn cue_bids_leave_the_weak_inverted_raise_alone() {
        let sheets = BiddingSystem::Sheets.convention();
        let raise = [Suit(1, Clubs), Pass, Suit(3, Clubs), Pass];
        assert!(!sheets
            .refine2(Suit(4, Diamonds), &raise)
            .is_some_and(|bid| bid.is_cue()));
    }

    #[test]
    fn cue_bids_require_an_uncontested_fit_and_show_skipped_controls() {
        let diamonds = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(3, Diamonds)];
        let not_a_cue = [
            [
                Suit(1, Hearts),
                Double,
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
    fn a_major_raise_can_start_a_cue_bid() {
        let strong = Hand::from("S AKQJ32 H AJ32 D A32".parse::<Cards>().unwrap());
        let minimum = Hand::from("S QJ432 H KQ32 D KJ32".parse::<Cards>().unwrap());
        for system in BiddingSystem::ALL {
            let table = system.convention();
            assert_eq!(
                table.bid_for(&[], &strong),
                Suit(1, Spades),
                "{}",
                system.name()
            );
            for level in [2, 3] {
                let raise = [Suit(1, Spades), Pass, Suit(level, Spades), Pass];
                assert_eq!(
                    table.bid_for(&raise, &strong),
                    Suit(4, Clubs),
                    "{} {raise:?}",
                    system.name()
                );
                assert_eq!(
                    table.matcher(&raise).bid_for(&strong),
                    Suit(4, Clubs),
                    "{} {raise:?}",
                    system.name()
                );
                assert_ne!(
                    table.bid_for(&raise, &minimum),
                    Suit(4, Clubs),
                    "{} {raise:?}",
                    system.name()
                );

                let cue = [raise.as_slice(), &[Suit(4, Clubs), Pass]].concat();
                assert_eq!(table.situation(&cue).unwrap().asking().unwrap().1, Spades);
                assert!(table.refine2(Suit(4, Spades), &cue).is_some());
            }
            let single_raise = [Suit(1, Spades), Pass, Suit(2, Spades), Pass];
            let cue = table.refine2(Suit(4, Clubs), &single_raise).unwrap();
            assert!(cue.fits(&minimum), "{}", system.name());
            assert!(
                !table
                    .situation(&single_raise)
                    .unwrap()
                    .worth_cueing(&minimum, Spades),
                "{}",
                system.name()
            );
        }
    }

    #[test]
    fn cue_bid_leaves_game_blackwood_or_slam_in_the_agreed_major() {
        let jacoby = [Suit(1, Hearts), Pass, NT(2), Pass];
        let cue = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(3, Clubs), Pass];
        for system in BiddingSystem::ALL {
            let table = system.convention();
            let bid = |auction, cards: &str| {
                table.bid_for(auction, &Hand::from(cards.parse::<Cards>().unwrap()))
            };

            let opener = "S A32 H AKQ432 D 43 C A2";
            assert_eq!(
                bid(&jacoby[..], opener),
                Suit(3, Clubs),
                "{}",
                system.name()
            );
            // Jacoby leaves room to show a spade control below four hearts.
            // A minimum with the club ace still rebids the game.
            assert_eq!(
                bid(&jacoby[..], "S AKQ H AKQ432 D 43 C 32"),
                Suit(3, Spades)
            );
            assert_eq!(
                bid(&jacoby[..], "S J32 H AK6432 D 43 C A2"),
                Suit(4, Hearts)
            );

            let weak = "S KQJ H T987 D QJ5 C KJ3";
            assert_eq!(bid(&cue[..], weak), Suit(4, Hearts), "{}", system.name());
            let slam = table.refine2(Suit(6, Hearts), &cue).unwrap();
            let (min, _) = slam.bounds();
            assert_eq!(min.first_round_control[Diamonds], 1);
            assert_eq!(min.first_round_control[Spades], 1);
            let signoff = [cue.as_slice(), &[Suit(4, Hearts), Pass]].concat();
            assert_eq!(bid(&signoff, opener), Pass, "{}", system.name());

            assert_eq!(table.situation(&cue).unwrap().asking().unwrap().1, Hearts);
            let strong = "S A54 H AKJ9 D AK5 C QJ3";
            let opposite = "S QJ3 H QT8765 D QJ C AK";
            assert_eq!(
                bid(&jacoby[..], opposite),
                Suit(3, Clubs),
                "{}",
                system.name()
            );
            let decision = bid(&cue[..], strong);
            assert!(
                matches!(decision, NT(4) | Suit(6, Hearts)),
                "{}: {decision:?}",
                system.name()
            );
            let ask = [cue.as_slice(), &[NT(4), Pass]].concat();
            let answer = match system {
                BiddingSystem::Sayc => Suit(5, Diamonds), // One ace.
                BiddingSystem::TwoOverOne | BiddingSystem::Sheets => Suit(5, Clubs), // One key card.
            };
            assert_eq!(bid(&ask, opposite), answer, "{}", system.name());
        }
    }

    #[test]
    fn return_cue_shows_control_and_signoff_denies_the_last_control() {
        let clubs = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(3, Clubs), Pass];
        let diamonds = [clubs.as_slice(), &[Suit(3, Diamonds), Pass]].concat();
        let skipped_clubs = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(3, Diamonds), Pass];
        let returning = Hand::from("S KQJ H T987 D A54 C KQ3".parse::<Cards>().unwrap());
        let no_spades = Hand::from("S K32 H AKQ432 D 43 C A2".parse::<Cards>().unwrap());
        let has_spades = Hand::from("S AQ2 H AKQ432 D 43 C A2".parse::<Cards>().unwrap());
        for system in BiddingSystem::ALL {
            let table = system.convention();
            assert_eq!(
                table.bid_for(&clubs, &returning),
                Suit(3, Diamonds),
                "{}",
                system.name()
            );
            let (min, _) = table.refine2(Suit(3, Diamonds), &clubs).unwrap().bounds();
            assert_eq!(min.first_round_control[Diamonds], 1);
            let situation = table.situation(&diamonds).unwrap();
            assert_eq!(situation.promised().first_round_control[Diamonds], 1);
            assert_eq!(
                table.bid_for(&diamonds, &no_spades),
                Suit(4, Hearts),
                "{}",
                system.name()
            );
            let (_, max) = table.refine2(Suit(4, Hearts), &diamonds).unwrap().bounds();
            assert_eq!(max.first_round_control[Spades], 0);
            let decision = table.bid_for(&diamonds, &has_spades);
            assert!(
                matches!(decision, NT(4) | Suit(6, Hearts)),
                "{}: {decision:?}",
                system.name()
            );

            // If opener bypassed clubs, continuing over 3D also promises
            // clubs, even though the return cue names spades.
            let (min, _) = table
                .refine2(Suit(3, Spades), &skipped_clubs)
                .unwrap()
                .bounds();
            assert_eq!(min.first_round_control[Clubs], 1);
            assert_eq!(min.first_round_control[Spades], 1);
        }
    }
}
