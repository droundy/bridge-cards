//! First-round control bids after uncontested raises of a suit opening.

use super::compete::asking::{Asking, Scheme};
use super::compete::{Judgeable, Scored};
use super::datagen::game_in;
use super::sayc::is_major;
use super::{Auctions, Convention, Explanation, Forcing};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use display_as::{format_as, HTML};
use wording::Text;

const CUE: &str = "Cue bid";
const RETURN: &str = "Return cue";
const SLAM: &str = "Slam after a cue bid";
const PASS: &str = "Pass after the cue auction";
const SIGNOFF: &str = "Sign-off after a cue bid";
const SLAM_INTEREST: u8 = 16;
const JACOBY_REBID: &str = "Rebid after Jacoby 2NT";

/// How this system raises a minor.
#[derive(Clone, Copy)]
pub(super) enum MinorRaises {
    Natural,
    Inverted,
}

/// How opener answers Jacoby 2NT in this system.
#[derive(Clone, Copy)]
pub(super) enum JacobyRebids {
    /// Opener cues a control at once, or bids game.
    Cues,
    /// Opener rebids as the SAYC booklet says, showing shortness or
    /// strength ([`jacoby_rebids`]), and responder may cue after that.
    Booklet,
}

/// The raises this system starts cue auctions after.
#[derive(Clone, Copy)]
pub(super) struct Raises {
    pub(super) minors: MinorRaises,
    pub(super) jacoby: JacobyRebids,
}

#[derive(Clone, Copy)]
enum Raise {
    Natural,
    Inverted,
    Jacoby,
    /// Jacoby 2NT and opener's booklet rebid, which leaves room below game.
    AfterJacoby(Bid),
}

/// Opener's rebids over Jacoby 2NT in `major` by the SAYC booklet, each with
/// its description and bounds: three of a side suit shows a singleton or
/// void, and without shortness three of the major shows 18+ points, 3NT
/// 15–17 and four of the major a minimum.  Shortness comes first.
fn jacoby_rebids(major: Suit) -> Vec<(Bid, &'static str, HandValuation, HandValuation)> {
    let sides = || Suit::ALL.into_iter().filter(move |&suit| suit != major);
    let mut rebids: Vec<_> = sides()
        .map(|short| {
            let mut max = HandValuation::MAX;
            max.length[short] = 1;
            (Bid::Suit(3, short), "Singleton or void", HandValuation::MIN, max)
        })
        .collect();
    let mut no_shortness = HandValuation::MIN;
    for side in sides() {
        no_shortness.length[side] = 2;
    }
    rebids.extend([
        (Bid::Suit(3, major), "18+ points, no shortness", no_shortness.with_lhcp(18), HandValuation::MAX),
        (Bid::NT(3), "15–17 points, no shortness", no_shortness.with_lhcp(15), HandValuation::MAX.with_lhcp(17)),
        (Bid::Suit(4, major), "Minimum, no shortness", no_shortness, HandValuation::MAX.with_lhcp(14)),
    ]);
    rebids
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

fn starts(raises: Raises) -> Vec<(Suit, Raise)> {
    use Suit::*;
    let minor = match raises.minors {
        MinorRaises::Natural => Raise::Natural,
        MinorRaises::Inverted => Raise::Inverted,
    };
    let mut starts = vec![(Clubs, minor), (Diamonds, minor)];
    for major in [Hearts, Spades] {
        starts.push((major, Raise::Natural));
        match raises.jacoby {
            JacobyRebids::Cues => starts.push((major, Raise::Jacoby)),
            JacobyRebids::Booklet => starts.extend(
                jacoby_rebids(major)
                    .into_iter()
                    .filter(|&(rebid, ..)| rebid < game_in(Some(major)))
                    .map(|(rebid, ..)| (major, Raise::AfterJacoby(rebid))),
            ),
        }
    }
    starts
}

/// `bid` as it is written in an auction pattern.
fn token(bid: Bid) -> String {
    super::bids_string(&[bid]).trim().to_owned()
}

fn cue_start(trumps: Suit, raise: Raise) -> String {
    let raise = match raise {
        Raise::Jacoby => "2N".to_owned(),
        Raise::AfterJacoby(rebid) => format!("2N P {}", token(rebid)),
        Raise::Natural => format!("[23]{trumps:?}"),
        Raise::Inverted => format!("2{trumps:?}"),
    };
    format!("^(P )*1{trumps:?} P {raise} P")
}

/// The side suits in the order they can be shown, and how many of them can
/// be shown below game.  Jacoby 2NT leaves the three level free. Over a
/// natural raise, keep the lower game tries and use 3S for the spade control
/// below four of hearts.  After opener's rebid over Jacoby 2NT, each side
/// suit is cued as cheaply as it can be; one that only game or more could
/// show comes last and is never cued, so it stays unshown.
fn calls(trumps: Suit, raise: Raise) -> ([(Bid, Suit); 3], usize) {
    if let Raise::AfterJacoby(rebid) = raise {
        let level = rebid.level().expect("a contract");
        let mut calls = Suit::ALL
            .into_iter()
            .filter(|&suit| suit != trumps)
            .map(|suit| {
                let here = Bid::Suit(level, suit);
                (if here > rebid { here } else { Bid::Suit(level + 1, suit) }, suit)
            });
        let mut calls = [(); 3].map(|()| calls.next().unwrap());
        calls.sort_by_key(|&(bid, _)| bid);
        let game = game_in(Some(trumps));
        return (calls, calls.iter().filter(|&&(bid, _)| bid < game).count());
    }
    let jacoby = matches!(raise, Raise::Jacoby);
    (below_game(trumps, jacoby), 3)
}

/// [`calls`] straight after a raise.
fn below_game(trumps: Suit, jacoby: bool) -> [(Bid, Suit); 3] {
    if trumps == Suit::Hearts && !jacoby {
        return [
            (Bid::Suit(3, Suit::Spades), Suit::Spades),
            (Bid::Suit(4, Suit::Clubs), Suit::Clubs),
            (Bid::Suit(4, Suit::Diamonds), Suit::Diamonds),
        ];
    }
    let level = if jacoby { 3 } else { 4 };
    let mut sides = Suit::ALL.into_iter().filter(|&suit| suit != trumps);
    [(); 3].map(|()| {
        let side = sides.next().unwrap();
        (Bid::Suit(level, side), side)
    })
}

/// The controls established so far and the ones the last bidder denied.
/// A return confirms that the other hand covers all those denials.
#[derive(Clone, Copy, Debug)]
pub(super) struct Exchange {
    pub(super) trumps: Suit,
    calls: [(Bid, Suit); 3],
    /// How many of `calls` can be bid below game: the rest are never shown.
    len: usize,
    /// Whether the exchange started after opener's booklet rebid over
    /// Jacoby 2NT.
    pub(super) after_rebid: bool,
    /// Whether partner has signed off in game, which the hand to call can
    /// pass, or overrule by asking or bidding slam.
    pub(super) signed_off: bool,
    next: usize,
    shown: [bool; 3],
    skipped: [bool; 3],
}

impl Exchange {
    fn new(trumps: Suit, raise: Raise) -> Self {
        let (calls, len) = calls(trumps, raise);
        Self {
            trumps,
            calls,
            len,
            after_rebid: matches!(raise, Raise::AfterJacoby(_)),
            signed_off: false,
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

    /// The least that a hand holds to cover every control that nobody has
    /// shown, as an asker or slam bidder must.
    fn covering_unshown(self) -> HandValuation {
        let mut min = HandValuation::MIN;
        for suit in self.unshown() {
            min.first_round_control[suit] = 1;
        }
        min
    }

    /// Signing off denies the last unshown control when its cue is still
    /// available. A hand that holds it can ask, bid slam or show the cue.
    fn signoff_max(self) -> HandValuation {
        let mut max = HandValuation::MAX;
        let mut unshown = self.unshown();
        if let (Some(suit), None) = (unshown.next(), unshown.next()) {
            if self.calls[self.next..self.len]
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
    (trumps == raised && is_major(*trumps) && leading.iter().all(|&b| b == Bid::Pass))
        .then_some(*trumps)
}

/// The exchange that `history` starts, as `table` reads it, and the calls
/// after its start.  After Jacoby 2NT, a rebid that `table` reads as the
/// booklet's starts it one round later.
fn start<'a>(table: &Convention, history: &'a [Bid]) -> Option<(Exchange, &'a [Bid])> {
    // The longest exchange: three passes, the opening, the raise and the
    // rebid after Jacoby 2NT, three cues, each with its pass, and the
    // sign-off with its pass.
    if history.len() > 17 {
        return None;
    }
    let first = history.iter().position(|&bid| bid != Bid::Pass)?;
    let [Bid::Suit(1, trumps), Bid::Pass, raise, Bid::Pass, rest @ ..] = &history[first..] else {
        return None;
    };
    let jacoby = *raise == Bid::NT(2) && is_major(*trumps);
    if let ([rebid, Bid::Pass, after @ ..], true) = (rest, jacoby) {
        if table.refine(&history[..=first + 4]).is_some_and(|c| c.is_jacoby_rebid()) {
            return Some((Exchange::new(*trumps, Raise::AfterJacoby(*rebid)), after));
        }
    }
    let natural = matches!(raise, Bid::Suit(2 | 3, suit) if suit == trumps);
    let kind = if jacoby { Raise::Jacoby } else { Raise::Natural };
    (jacoby || natural).then(|| (Exchange::new(*trumps, kind), rest))
}

/// The suit to evaluate before the first cue of the exchange.
pub(super) fn starting_fit(table: &Convention, history: &[Bid]) -> Option<Suit> {
    let (state, rest) = start(table, history)?;
    rest.is_empty().then_some(state.trumps)
}

/// The active control exchange after one or more cues and a pass, or after
/// those and partner's sign-off in game and a pass ([`Exchange::signed_off`]).
/// Each call of it has to be one that `table` reads as a cue, not merely a
/// bid that a cue could be: another entry, such as a game try, may make the
/// same bid without promising the control.
pub(super) fn active(table: &Convention, history: &[Bid]) -> Option<Exchange> {
    let (mut state, mut rest) = start(table, history)?;
    if rest.is_empty() {
        return None;
    }
    let read_as = |rest: &[Bid], what: fn(&Convention) -> bool| {
        table.refine(&history[..=history.len() - rest.len()]).is_some_and(|bid| what(&bid))
    };
    while let [call, Bid::Pass, more @ ..] = rest {
        let Some(index) = state.calls[..state.len].iter().position(|&(cue, _)| cue == *call) else {
            break;
        };
        if index < state.next || !read_as(rest, Convention::is_cue) {
            return None;
        }
        state = state.advance(index);
        rest = more;
    }
    match rest {
        [] => Some(state),
        [_, Bid::Pass] if read_as(rest, Convention::is_cue_signoff) => {
            Some(Exchange { signed_off: true, ..state })
        }
        _ => None,
    }
}

/// Each possible prefix of the exchange, excluding the auction before the
/// first cue. There are only three controls, each of which can be bid once.
fn replies(trumps: Suit, raise: Raise) -> Vec<(String, Exchange)> {
    fn extend(prefix: &str, state: Exchange, out: &mut Vec<(String, Exchange)>) {
        for index in state.next..state.len {
            let next = format!("{prefix} {} P", token(state.calls[index].0));
            let advanced = state.advance(index);
            extend(&next, advanced, out);
            out.push((next, advanced));
        }
    }
    let mut out = Vec::new();
    extend(
        &cue_start(trumps, raise),
        Exchange::new(trumps, raise),
        &mut out,
    );
    out
}

/// Each exchange that `raises` can start, after one or more cues: the calls
/// before the next one, without and with partner's sign-off in game, as
/// auction patterns, and what has been shown.
fn exchanges(raises: Raises) -> impl Iterator<Item = (String, String, Exchange)> {
    starts(raises).into_iter().flat_map(|(trumps, raise)| replies(trumps, raise)).map(|(prefix, state)| {
        let signed_off = format!("{prefix} {} P", token(game_in(Some(state.trumps))));
        (prefix, signed_off, state)
    })
}

/// The judgement's asks for aces or key cards by `scheme` in a cue auction,
/// in its trumps.  The asker holds every control that nobody has shown, but
/// over partner's sign-off there is no cue left to find a missing one with,
/// and the answer to the ask shows it.
pub(super) fn asks(scheme: Scheme, raises: Raises) -> impl Iterator<Item = Judgeable> {
    let asks = exchanges(raises).flat_map(|(prefix, signed_off, state)| {
        [(format!("{prefix} 4N$"), state.covering_unshown()), (format!("{signed_off} 4N$"), HandValuation::MIN)]
    });
    by_need(asks).into_iter().map(move |(min, auctions)| Asking::Cued(scheme).option(auctions, min))
}

/// The auctions that need the same of a hand, together, so that a table has
/// an option for each need and not for each of its hundreds of auctions.
fn by_need(auctions: impl Iterator<Item = (String, HandValuation)>) -> Vec<(HandValuation, Vec<String>)> {
    let mut found: Vec<(HandValuation, Vec<String>)> = Vec::new();
    for (auction, min) in auctions {
        match found.iter_mut().find(|(need, _)| *need == min) {
            Some((_, auctions)) => auctions.push(auction),
            None => found.push((min, vec![auction])),
        }
    }
    found
}

/// The slams in the agreed suit, which the judgement bids when they help.
/// They need every control that nobody has shown, even over a sign-off.
pub(super) fn slams(raises: Raises) -> impl Iterator<Item = Judgeable> {
    let slams = exchanges(raises).flat_map(|(prefix, signed_off, state)| {
        [prefix, signed_off].map(|calls| (format!("{calls} 6{:?}$", state.trumps), state.covering_unshown()))
    });
    let description = "With every first-round control that nobody has shown";
    by_need(slams).into_iter().map(move |(min, auctions)| (Scored::AfterCues, Convention::judgeable(SLAM, description, auctions, min, Forcing::Passable)))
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

    pub(super) fn is_jacoby_rebid(&self) -> bool {
        matches!(self, Convention::Simple { the_name: JACOBY_REBID, .. })
    }

    pub(super) fn is_cue_pass(&self) -> bool {
        matches!(self, Convention::Simple { the_name: PASS, .. })
    }

    fn is_cue_signoff(&self) -> bool {
        matches!(self, Convention::Simple { the_name: SIGNOFF, .. })
    }

    /// Opener shows the cheapest first-round control below game in trumps.
    /// Over Jacoby 2NT a direct return to game is available with any hand.
    pub(super) fn add_cue_bids(&mut self, asks: bool, raises: Raises) {
        let over_natural = Text::from("at four over a natural raise, with")
            + Bid::Suit(3, Suit::Spades)
            + "below four of"
            + Suit::Hearts
            + ".";
        let over_jacoby = match raises.jacoby {
            JacobyRebids::Cues => "Cue at three over Jacoby 2NT or",
            JacobyRebids::Booklet => {
                "Over Jacoby 2NT opener first rebids: three of a side suit shows a singleton or \
                 void, and with no shortness three of the major shows 18+ points, 3NT 15–17 and \
                 four of the major a minimum. Responder then cues each side suit as cheaply as \
                 it can below game. Cue"
            }
        };
        let mut explanation = vec![
            Text::from(format!(
                "After an uncontested raise, cue with {SLAM_INTEREST}+ suit high card points \
                 in trumps and, over a natural raise, a game worth bidding. Six of trumps must \
                 beat game if partner covers the missing controls. Cues show an ace or a void. \
                 {over_jacoby}"
            )) + over_natural,
        ];
        let mut reply = Text::from(
            "A return cue covers partner's skipped suits and shows its own suit. Skipping \
             denies control. Signing off in game denies a lone unshown control \
             that can still be cued. Either hand can bid slam when every side control is \
             accounted for. Partner passes the slam, and passes the sign-off \
             unless slam is worth bidding all the same.",
        );
        if asks {
            reply += "With the side controls accounted for, the judgement can ask for \
                 aces or key cards with 4NT. Over partner's sign-off it can ask even \
                 without them, since the answer tells it what is missing.";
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

        if let JacobyRebids::Booklet = raises.jacoby {
            self.add_jacoby_rebids();
        }
        for (trumps, raise) in starts(raises) {
            let state = Exchange::new(trumps, raise);
            for (index, &(call, _)) in state.calls[..state.len].iter().enumerate() {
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
            // Partner's slam is passed, whether or not it came over a
            // sign-off.  Passing partner's sign-off comes after the
            // judgement's slams ([`slams`], [`Convention::add_cue_replies`]).
            let game = token(game_in(Some(trumps)));
            self.add_passable(
                PASS,
                replies(trumps, raise).into_iter().flat_map(|(prefix, _)| {
                    [format!("{prefix} 6{trumps:?} P P$"), format!("{prefix} {game} P 6{trumps:?} P P$")]
                }),
                "",
                HandValuation::MAX,
            );
            if matches!(raise, Raise::Jacoby | Raise::AfterJacoby(_)) {
                self.add_passable(
                    "Game after Jacoby 2NT",
                    [format!("{} 4{trumps:?}$", cue_start(trumps, raise))],
                    "To play",
                    HandValuation::MAX,
                );
            }
        }
    }

    /// Opener's rebids over Jacoby 2NT by the SAYC booklet ([`jacoby_rebids`]).
    fn add_jacoby_rebids(&mut self) {
        for major in [Suit::Hearts, Suit::Spades] {
            for (rebid, description, min, max) in jacoby_rebids(major) {
                self.add(Convention::Simple {
                    the_name: JACOBY_REBID,
                    auctions: Auctions::new([format!("^(P )*1{major:?} P 2N P {}$", token(rebid))]).unwrap(),
                    the_description: format_as!(HTML, description),
                    max,
                    min,
                    forcing: if rebid < game_in(Some(major)) { Forcing::GameForcing } else { Forcing::Passable },
                });
            }
        }
    }

    /// An entry that partner may pass, of any hand up to `max`.
    fn add_passable(
        &mut self,
        name: &'static str,
        auctions: impl IntoIterator<Item = String>,
        description: &str,
        max: HandValuation,
    ) {
        self.add(Convention::Simple {
            the_name: name,
            auctions: Auctions::new(auctions).unwrap(),
            the_description: format_as!(HTML, description),
            max,
            min: HandValuation::MIN,
            forcing: Forcing::Passable,
        });
    }

    fn add_control_cue(
        &mut self,
        name: &'static str,
        prefix: &str,
        call: Bid,
        min: HandValuation,
        max: HandValuation,
    ) {
        self.add(Convention::Simple {
            the_name: name,
            auctions: Auctions::new([format!("{prefix} {}$", token(call))]).unwrap(),
            the_description: format_as!(HTML, ""),
            max,
            min,
            forcing: Forcing::GameForcing,
        });
    }

    /// Return cues and sign-offs, and passes of a sign-off, after the
    /// judgement can ask or bid slam.
    pub(super) fn add_cue_replies(&mut self, raises: Raises) {
        for (trumps, raise) in starts(raises) {
            let game = token(game_in(Some(trumps)));
            for (prefix, state) in replies(trumps, raise) {
                for index in state.next..state.len {
                    let (min, max) = state.cue_bounds(index);
                    self.add_control_cue(RETURN, &prefix, state.calls[index].0, min, max);
                }
                self.add_passable(SIGNOFF, [format!("{prefix} {game}$")], "To play", state.signoff_max());
            }
            self.add_passable(
                PASS,
                replies(trumps, raise)
                    .into_iter()
                    .map(|(prefix, _)| format!("{prefix} {game} P P$")),
                "",
                HandValuation::MAX,
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::Tables;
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
                assert_eq!(situation.ask_by(crate::Bid::NT(4)).unwrap().trumps, Some(trumps));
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
            if system == BiddingSystem::Sheets {
                assert_eq!(min.first_round_control[Diamonds], 1);
                assert_eq!(max.first_round_control[Clubs], 0);
            } else {
                // The booklet's 3D shows shortness, not a control.
                assert!(meaning.is_jacoby_rebid(), "{}", system.name());
                assert_eq!(max.length[Diamonds], 1, "{}", system.name());
            }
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
                assert_eq!(table.situation(&cue).unwrap().ask_by(crate::Bid::NT(4)).unwrap().trumps, Some(Spades));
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
        // Only Sheets cues straight over Jacoby 2NT.
        {
            let system = BiddingSystem::Sheets;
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
            // Over the sign-off opener may pass or ask, since the answer
            // shows what is missing.  (Opposite this hand, with neither of
            // the top diamonds, the placing after the answer still bids six,
            // one of the few slams that the double-dummy count of seeded
            // deals finds going down.)
            let signoff = [cue.as_slice(), &[Suit(4, Hearts), Pass]].concat();
            let over = bid(&signoff, opener);
            assert!(matches!(over, Pass | NT(4)), "{}: {over:?}", system.name());

            assert_eq!(table.situation(&cue).unwrap().ask_by(crate::Bid::NT(4)).unwrap().trumps, Some(Hearts));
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
        {
            let system = BiddingSystem::Sheets;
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

    #[test]
    fn sayc_opener_rebids_over_jacoby_as_the_booklet_says() {
        let jacoby = [Suit(1, Hearts), Pass, NT(2), Pass];
        for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
            let table = system.convention();
            let bid = |auction: &[_], cards: &str| {
                table.bid_for(auction, &Hand::from(cards.parse::<Cards>().unwrap()))
            };
            for (cards, rebid) in [
                ("S A32 H AKQ43 D 5 C K432", Suit(3, Diamonds)),
                ("S A32 H AKQ432 D 43 C A2", Suit(3, Hearts)),
                ("S KQ3 H AQ832 D K4 C 432", NT(3)),
                ("S J32 H AK643 D 43 C A32", Suit(4, Hearts)),
            ] {
                assert_eq!(bid(&jacoby, cards), rebid, "{} {cards}", system.name());
                assert!(table.refine2(rebid, &jacoby).unwrap().is_jacoby_rebid());
            }
        }
    }

    #[test]
    fn sayc_cues_start_after_the_jacoby_rebid() {
        let short = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(3, Diamonds), Pass];
        let notrump = [Suit(1, Hearts), Pass, NT(2), Pass, NT(3), Pass];
        for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
            let table = system.convention();
            // After 3D the side suits are cued as 3S, 4C and 4D: 4C shows
            // clubs and denies spades.
            let (min, max) = table.refine2(Suit(4, Clubs), &short).unwrap().bounds();
            assert!(table.refine2(Suit(4, Clubs), &short).unwrap().is_cue());
            assert_eq!(min.first_round_control[Clubs], 1, "{}", system.name());
            assert_eq!(max.first_round_control[Spades], 0, "{}", system.name());
            let returned = [short.as_slice(), &[Suit(4, Clubs), Pass]].concat();
            assert!(table.refine2(Suit(4, Diamonds), &returned).unwrap().is_cue());
            let situation = table.situation(&returned).unwrap();
            assert_eq!(situation.cue_signoff(), Some(Suit(4, Hearts)));

            // After 3NT no spade cue is left below 4H, so spades stay
            // unshown however the exchange goes.
            assert!(table.refine2(Suit(4, Clubs), &notrump).unwrap().is_cue());
            assert!(!table
                .refine2(Suit(4, Spades), &notrump)
                .is_some_and(|bid| bid.is_cue()));
            let both = [notrump.as_slice(), &[Suit(4, Clubs), Pass, Suit(4, Diamonds), Pass]].concat();
            let exchange = super::active(&table, &both).unwrap();
            assert!(exchange.unshown().any(|suit| suit == Spades), "{}", system.name());

            // Opener's minimum leaves no room to cue.
            let minimum = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(4, Hearts), Pass];
            assert!(super::active(&table, &minimum).is_none());

            // Passes before the opening still leave the whole exchange: three
            // passes, the opening, the raise, the rebid and three cues.
            for passes in 0..=3 {
                let mut cued = vec![Pass; passes];
                cued.extend([short.as_slice(), &[Suit(3, Spades), Pass, Suit(4, Clubs), Pass]].concat());
                let exchange = super::active(&table, &cued).unwrap_or_else(|| panic!("{}: {cued:?}", system.name()));
                assert!(table.refine2(Suit(4, Diamonds), &cued).unwrap().is_cue(), "{}: {cued:?}", system.name());
                cued.extend([Suit(4, Diamonds), Pass]);
                let all = super::active(&table, &cued).unwrap_or_else(|| panic!("{}: {cued:?}", system.name()));
                assert_eq!(all.unshown().count(), 0, "{}: {cued:?}", system.name());
                assert!(exchange.unshown().count() > 0);
            }
        }
    }

    /// A deal from abridgegame.com, where opener signed off over
    /// responder's diamond cue, holding the club ace but not the control of
    /// hearts that a return cue would have shown.  Responder, with a void in
    /// diamonds and three of the four top cards in trumps and hearts, used
    /// to pass the sign-off in game with thirteen tricks cold: now it asks.
    #[test]
    fn the_cue_bidder_may_overrule_a_sign_off() {
        let north = Hand::from("S AK65 H A108652 D C Q54".parse::<Cards>().unwrap());
        let south = Hand::from("S QJ1098 H 4 D Q10 C AKJ93".parse::<Cards>().unwrap());
        let signed_off = [Pass, Suit(1, Spades), Pass, NT(2), Pass, Suit(3, Hearts), Pass, Suit(4, Diamonds), Pass, Suit(4, Spades), Pass];
        for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
            let table = system.convention();
            // East deals, and East and West pass throughout.
            let mut auction = vec![Pass];
            while auction.len() < 4 || auction[auction.len() - 3..] != [Pass, Pass, Pass] {
                let hand = match auction.len() % 4 {
                    1 => &south,
                    3 => &north,
                    _ => {
                        auction.push(Pass);
                        continue;
                    }
                };
                auction.push(table.bid_for(&auction, hand));
            }
            let name = system.name();
            assert!(auction.starts_with(&signed_off), "{name}: {auction:?}");
            let exchange = super::active(&table, &signed_off).unwrap();
            assert!(exchange.signed_off, "{name}");
            let over = table.bid_for(&signed_off, &north);
            assert_ne!(over, Pass, "{name}: {auction:?}");
            let contract = auction.iter().rev().find(|bid| bid.is_contract()).copied();
            assert!(matches!(contract, Some(Suit(6 | 7, Spades))), "{name}: {auction:?}");
            // With nothing outside its top trumps and the void, it passes.
            let weaker = Hand::from("S AK65 H 1098652 D C 543".parse::<Cards>().unwrap());
            assert_eq!(table.bid_for(&signed_off, &weaker), Pass, "{name}");
            // A slam bid over the sign-off is passed, as the table says.
            let slam = [signed_off.as_slice(), &[Suit(6, Spades), Pass]].concat();
            assert_eq!(table.bid_for(&slam, &south), Pass, "{name}");
            let passed = [slam.as_slice(), &[Pass]].concat();
            assert!(table.refine(&passed).is_some_and(|bid| bid.is_cue_pass()), "{name}");
        }
    }

    #[test]
    fn the_longest_exchange_can_be_signed_off() {
        // Three passes, Jacoby with opener's shortness, three cues and the
        // sign-off: seventeen calls.
        let cues = [Pass, Pass, Pass, Suit(1, Spades), Pass, NT(2), Pass, Suit(3, Clubs), Pass, Suit(3, Diamonds), Pass, Suit(3, Hearts), Pass, Suit(4, Clubs), Pass];
        let table = BiddingSystem::Sayc.convention();
        let exchange = super::active(&table, &cues).unwrap();
        assert!(!exchange.signed_off);
        let signed_off = [cues.as_slice(), &[Suit(4, Spades), Pass]].concat();
        let exchange = super::active(&table, &signed_off).unwrap();
        assert!(exchange.signed_off);
        assert_eq!(exchange.trumps, Spades);
    }
}
