//! Bidding advice: what the auction has shown so far and which bids suit a
//! hand, put into words from the same tables the robot bids by.
//!
//! Each bid means a box of bounds on a `HandValuation`, so the advice reads
//! every bound as a phrase such as "5+ spades" or "6–9 high card points".
//! When describing a bid it leaves out bounds that only shape a balanced hand
//! or break a tie with another bid, such as the "at most 5 hearts" of a 1S
//! opening.  The bid the robot would make is the fitting one whose table entry
//! comes first (`first_fit`), and the other bids are explained by the bounds
//! the hand misses.  A game or slam needs about so many points between the
//! partnership, so the advice weighs the hand against what partner has
//! shown, and turns them into the contracts worth aiming for (see
//! `contracts`).  The
//! advice is arranged by strain: for each, the contracts to aim for and then
//! the closest bids about it.  The sentences are built with `wording`, so
//! counts, lists and verbs agree wherever a phrase ends up, and the advice
//! reads the same as HTML or plain text.
use super::{compete, legal_bids, Convention, Fit, Forcing, ShapeRule};
use crate::Bid;
use bridge_deck::{Cards, HandValuation, Suit};
#[cfg(test)]
use display_as::format_as;
use display_as::{with_template, DisplayAs, Format, FormattedString, LaTeX, HTML, UTF8};
#[cfg(test)]
use expect_test::{expect, Expect};
use std::fmt::{self, Formatter};
use wording::{
    and, at_least, between, count, has_only, numbered, or, then, Amount, Form, Markup, Number, Text, Word,
};

mod contracts;

const HCP: Word = Word::noun("high card point", "high card points");
const LHCP: Word = Word::noun("long high card point", "long high card points");
const SHCP: Word = Word::noun("suit high card point", "suit high card points");
const LOSER: Word = Word::noun("loser", "losers");
const ACE: Word = Word::noun("ace", "aces");
const KING: Word = Word::noun("king", "kings");
const KEY_CARD: Word = Word::noun("key card", "key cards");
const CARD: Word = Word::noun("card", "cards");

fn you() -> Text {
    numbered("you", Number::Plural)
}

/// HTML that a table entry wrote out, which plain text and LaTeX show as the
/// text in it.
struct Raw(FormattedString<HTML>);

/// HTML as plain text: without its tags, and with its escapes undone.
fn plain(html: &str) -> String {
    let mut text = String::new();
    let mut in_tag = false;
    for c in html.chars() {
        match c {
            '<' => in_tag = true,
            '>' => in_tag = false,
            c if !in_tag => text.push(c),
            _ => {}
        }
    }
    [
        ("&lt;", "<"),
        ("&gt;", ">"),
        ("&quot;", "\""),
        ("&#x27;", "'"),
        ("&#x2f;", "/"),
        ("&amp;", "&"),
    ]
    .iter()
    .fold(text, |text, (escaped, c)| text.replace(escaped, c))
}

impl Markup for Raw {
    fn html(&self, _: Form, f: &mut Formatter) -> fmt::Result {
        f.write_str(self.0.as_str())
    }
    fn utf8(&self, _: Form, f: &mut Formatter) -> fmt::Result {
        f.write_str(&plain(self.0.as_str()))
    }
    fn latex(&self, _: Form, f: &mut Formatter) -> fmt::Result {
        LaTeX::escape(f, &plain(self.0.as_str()))
    }
}

/// How many cards a hand has in a suit, as in "3♠", with nothing between the
/// number and the suit.
struct Length(u8, Suit);

impl Markup for Length {
    fn html(&self, form: Form, f: &mut Formatter) -> fmt::Result {
        write!(f, "{}", self.0)?;
        Markup::html(&self.1, form, f)
    }
    fn utf8(&self, _: Form, f: &mut Formatter) -> fmt::Result {
        write!(f, "{}{}", self.0, self.1.unicode())
    }
    fn latex(&self, form: Form, f: &mut Formatter) -> fmt::Result {
        write!(f, "{}", self.0)?;
        Markup::latex(&self.1, form, f)
    }
}

/// A suit's symbol, as a heading, which is not a noun and so is never spelled
/// out in plain text.
struct Symbol(Suit);

impl Markup for Symbol {
    fn html(&self, form: Form, f: &mut Formatter) -> fmt::Result {
        Markup::html(&self.0, form, f)
    }
    fn utf8(&self, _: Form, f: &mut Formatter) -> fmt::Result {
        write!(f, "{}", self.0.unicode())
    }
    fn latex(&self, form: Form, f: &mut Formatter) -> fmt::Result {
        Markup::latex(&self.0, form, f)
    }
}

/// Advice on the next bid of an auction.
pub(crate) struct Advice {
    /// What each player has shown, the hand, and whether it must bid.
    situation: Vec<Text>,
    /// The bid the robot would make, then what follows it to end its
    /// sentence (a full stop, where the bid has no name of its own), and why,
    /// unless no bid fits.
    suggestion: Option<(Bid, &'static str, Text)>,
    /// For each strain worth mentioning, its heading, then the contracts in
    /// it to aim for and the other bids about it that come closest to fitting.
    strains: Vec<(Text, Vec<Line>)>,
}

#[with_template("[%" "%]" "advice.html")]
impl DisplayAs<HTML> for Advice {}

#[with_template("[%" "%]" "advice.txt")]
impl DisplayAs<UTF8> for Advice {}

/// A bid, and what to say about it.
#[derive(Clone)]
struct Line {
    bid: Bid,
    text: Text,
}

/// How many other bids the advice lists by strain, of each kind, so that it
/// fits on a screen.
const OTHERS: usize = 5;

/// How many IMPs better than passing the judgement must expect a call to be,
/// for the advice to list it, and how few IMPs of difference it takes to say
/// better or worse than passing.
const WORTH_A_LOOK: f64 = 0.5;

impl Convention {
    /// Advice for the player holding `hand` on the next bid after `history`.
    pub(crate) fn advice(&self, history: &[Bid], hand: Cards) -> Advice {
        let hand = super::Hand::from(hand);
        let n = history.len();
        let players = [
            ("Partner", 2),
            ("Your right-hand opponent", 1),
            ("Your left-hand opponent", 3),
            ("You", 0),
        ];
        let partner = self.shown(history, 2);
        let mut situation: Vec<_> = players
            .iter()
            .filter_map(|&(who, offset)| self.what_was_shown(history, who, offset))
            .collect();
        situation.push(hand_summary(&hand, &partner.min));
        situation.extend(contracts::together(&hand, &partner));
        // A hand that does not fit what its own earlier bids showed: a person
        // may bid so, though the robot does not.
        let me = self.shown_with(history, 0, false, Convention::stated);
        // Only by points and lengths: the robot's 1NT, say, may have a five-card
        // suit, so a shape that the bids call balanced is not held against it.
        let off_the_bids: Vec<Miss> = misses(&me.min, &me.max, &hand).0.into_iter().filter(|m| !matches!(m.feature, Feature::Shape(_))).collect();
        let outside = !off_the_bids.is_empty();
        if outside {
            situation.push(Text::from("Your hand does not fit what you have shown, which needs") + and(off_the_bids.into_iter().map(Miss::text)) + ".");
        }

        // The bid the robot would make, so that the advice never disagrees
        // with it.
        let robot = self.choose(history, &hand).map(|(bid, _)| bid);
        let mut bids = history.to_vec();
        bids.push(Bid::Pass);
        let candidates: Vec<Candidate> = legal_bids(history)
            .into_iter()
            .rev()
            .filter_map(|bid| {
                *bids.last_mut().unwrap() = bid;
                let meaning = self.refine(&bids)?;
                // The bids that the robot would not make are read from the
                // auction's deals alone, which is much quicker.
                let meaning = if Some(bid) == robot { meaning } else { meaning.deals_only() };
                let rank = self.first_fit(&bids, &hand, usize::MAX).map(|(i, _)| i);
                Some(Candidate::new(bid, meaning, &hand, rank, || {
                    super::cue::starting_fit(self, history)?;
                    Some(compete::cueing_needs(self.situation(history).is_some_and(|s| s.is_forced())))
                }))
            })
            .collect();
        let mut chosen = candidates.iter().find(|c| Some(c.bid) == robot);
        // With a hand outside what its bids showed, the robot makes no bid that
        // shows more, so it may pass or bid less than the judgement's best.
        // A person is told the best, and that the robot would not make it.
        let mut not_by_the_robot = false;
        if outside {
            let best = candidates
                .iter()
                .filter(|c| c.bid != Bid::Pass && c.merit.is_some())
                .max_by(|a, b| a.merit.partial_cmp(&b.merit).unwrap_or(std::cmp::Ordering::Equal));
            let robot_merit = match chosen {
                Some(c) => c.merit,
                None => Some(0.0),
            };
            if let (Some(best), Some(robot_merit)) = (best, robot_merit) {
                if best.merit.is_some_and(|m| m >= robot_merit + WORTH_A_LOOK) {
                    chosen = Some(best);
                    not_by_the_robot = true;
                }
            }
        }

        // Who is vulnerable is said only where it changes the robot's call.
        let vulnerable = self.vulnerable();
        if vulnerable != crate::Vulnerable::default() {
            let without = self.nobody_vulnerable().choose(history, &hand).map_or(Bid::Pass, |(bid, _)| bid);
            let robot = robot.unwrap_or(Bid::Pass);
            if without != robot {
                // Where the suggestion is not the robot's call, the robot's
                // call is named too.
                let robots = not_by_the_robot.then_some(robot);
                situation.extend(vulnerability_text(vulnerable.ours(n), vulnerable.theirs(n), robots, without));
            }
        }

        // Partner's bid forces us only if the opponent after them passed.
        let partner_forcing = if n >= 2 && history[n - 1] == Bid::Pass {
            self.check_forcing(&history[..n - 1])
        } else {
            Forcing::Passable
        };
        let pass = candidates.iter().find(|c| c.bid == Bid::Pass);
        situation.extend(match (partner_forcing, pass) {
            (Forcing::GameForcing, _) => Some(Text::from(
                "Partner's bid is game forcing, so keep bidding until you reach game.",
            )),
            (Forcing::Forcing, _) => Some(Text::from("Partner's bid is forcing, so you must bid.")),
            (_, Some(pass)) if !pass.fits() => Some(match (&pass.judged, &pass.meaning, chosen) {
                // What passing leaves, against the bid that does better.
                (Some(_), Convention::Judging { situation, .. }, Some(chosen)) if chosen.bid != Bid::Pass => {
                    Text::from("You should bid, since") + chosen.bid + "does better than leaving" + whose(situation) + situation.standing() + "."
                }
                (Some(_), _, _) => Text::from("You should bid, since passing would do worse."),
                (None, _, _) => Text::from("You should bid, since a pass would show") + pass.misses.clone() + ".",
            }),
            _ => None,
        });

        let suggestion = chosen.map(|c| {
            let mut reason = c.reason(&hand);
            if not_by_the_robot {
                if let Convention::Judging { call, situation, .. } = &c.meaning {
                    let weighed = situation.weigh(&hand);
                    reason = judged_text(*call, situation, &hand, true, &weighed).map_or(reason, |full| full.capitalized() + ".")
                        + "The robot would not bid it, since your hand does not fit what you have shown.";
                }
            }
            match c.named() {
                true => (c.bid, "", c.title() + "." + reason),
                false => (c.bid, ".", reason),
            }
        });
        // With nothing that fits, the robot passes; where that ends the
        // auction, the advice says so and names the contract it leaves.
        let suggestion = suggestion.or_else(|| Some((Bid::Pass, ".", passing_out(history)?)));

        let chosen_bid = chosen.map(|c| c.bid);
        let others = candidates.iter().filter(|c| Some(c.bid) != chosen_bid);
        let listable = others
            .clone()
            // Why not to pass is said above.
            .filter(|c| c.bid != Bid::Pass)
            // A call that the competitive judgement does not weigh is not one.
            .filter(|c| c.judged.is_some() || !matches!(c.meaning, Convention::Judging { .. }));
        let (mut judged, mut closest): (Vec<&Candidate>, Vec<&Candidate>) = listable.partition(|c| c.judged.is_some());
        // The judgement's calls worth a look are those that it expects to do
        // better than passing, the best first, and any that fit.
        judged.retain(|c| c.fits() || c.merit.is_some_and(|m| m >= WORTH_A_LOOK));
        judged.sort_by(|a, b| b.merit.partial_cmp(&a.merit).unwrap_or(std::cmp::Ordering::Equal));
        judged.truncate(OTHERS);
        // The table's, those that come closest to fitting.
        closest.sort_by_key(|c| (!c.fits(), c.distance));
        closest.truncate(OTHERS);
        closest.extend(judged);
        // What passing would leave is what the others are measured against,
        // so it is listed when it fits and whenever the judgement weighs it.
        closest.extend(others.clone().filter(|c| c.bid == Bid::Pass && (c.fits() || c.judged.is_some())));
        closest.sort_by_key(|c| c.bid.level());

        let contracts = self.contracts(history, &hand, &partner, chosen_bid, &candidates);
        let strains = Strain::all()
            .filter_map(|strain| {
                let lines: Vec<Line> = contracts
                    .iter()
                    // The suggestion already says why to bid it.  A bid that
                    // the judgement weighs says how often it makes, so what
                    // the yardstick says it needs would be a second
                    // verdict on it.
                    .filter(|(s, line)| {
                        *s == strain
                            && Some(line.bid) != chosen_bid
                            && !candidates.iter().any(|c| c.bid == line.bid && c.judged.is_some())
                    })
                    .map(|(_, line)| line.clone())
                    .chain(
                        closest
                            .iter()
                            .filter(|c| c.strain == strain)
                            .map(|c| c.comparison(chosen)),
                    )
                    .collect();
                if lines.is_empty() {
                    None
                } else {
                    Some((strain.label(), lines))
                }
            })
            .collect();

        Advice {
            situation,
            suggestion,
            strains,
        }
    }

    /// This meaning, but for a bid of the judgement's read from the auction's
    /// deals alone, even where no hand in them makes it
    /// (`compete::Situation::making_hands`).
    fn deals_only(self) -> Convention {
        match self {
            Convention::Judging { the_name, forcing, call, situation, .. } => Convention::Judging { the_name, forcing, call, situation, deal_again: false },
            meaning => meaning,
        }
    }

    /// The bounds that the meaning of a call in a table states of the hand
    /// that made it.  `self` must be a meaning as `refine` gives it from a
    /// table.  A bid that shows nothing, such as a slam ask, states nothing.
    fn stated(&self) -> Option<(HandValuation, HandValuation)> {
        match self {
            Convention::Simple { .. }
            | Convention::Rule { .. }
            | Convention::Forced { .. }
            | Convention::Explored { .. }
            | Convention::Judging { .. } => Some(self.bounds()),
            Convention::Either(options) if options.iter().all(|c| c.stated().is_some()) => {
                Some(self.bounds())
            }
            Convention::Either(_)
            | Convention::Ordered { .. }
            | Convention::Explore { .. }
            | Convention::Judged { .. } => None,
        }
    }

    /// What the entry states outright, as [`Convention::stated`], but what
    /// it probably shows ([`Convention::probable`]): for a bid of the
    /// judgement's, the probable range of the hands that make it.
    fn stated_probably(&self) -> Option<(HandValuation, HandValuation)> {
        self.stated().map(|_| self.probable())
    }

    /// The bids made by the player `offset` seats before the next bidder,
    /// with the bounds that their table entries state outright, and for the
    /// judgement's bids their probable ranges: what the advice reads them as.
    fn shown(&self, history: &[Bid], offset: usize) -> Shown {
        self.shown_with(history, offset, true, Convention::stated_probably)
    }

    /// The bids made by the player `offset` seats before the next bidder,
    /// with the bounds that `stated` gives their table entries, and with the
    /// bounds of passes left out where `passes` is false: a pass shows little,
    /// and what a judged pass shows is only the hull of the hands that it was
    /// made with in sampled deals.
    fn shown_with(&self, history: &[Bid], offset: usize, passes: bool, stated: impl Fn(&Convention) -> Option<(HandValuation, HandValuation)>) -> Shown {
        let n = history.len();
        let mut shown = Shown {
            bids: Vec::new(),
            min: HandValuation::MIN,
            max: HandValuation::MAX,
        };
        for i in (0..n).filter(|i| (n - i) % 4 == offset) {
            shown.bids.push((i, history[i]));
            if !passes && history[i] == Bid::Pass {
                continue;
            }
            if let Some((min, max)) = self.refine(&history[..=i]).and_then(|c| stated(&c)) {
                shown.min = shown.min.max(min);
                shown.max = shown.max.min(max);
            }
        }
        shown
    }

    /// The bounds on the hand that the bids of the player `offset` seats before
    /// the next bidder show, which are a minimum and a maximum of every count
    /// that a `HandValuation` has.
    pub(super) fn shown_bounds(
        &self,
        history: &[Bid],
        offset: usize,
    ) -> (HandValuation, HandValuation) {
        match self {
            Convention::Ordered { meanings, .. } => meanings.shown_bounds(history, offset, || {
                self.shown_bounds_unmemoised(history, offset)
            }),
            _ => self.shown_bounds_unmemoised(history, offset),
        }
    }

    /// The bounds that the known calls in `game` show of the hand at `seat`.
    pub(super) fn shown_by<C>(
        &self,
        game: &crate::GameState<C>,
        seat: crate::Seat,
    ) -> (HandValuation, HandValuation) {
        let bids = game.known_bids();
        self.shown_bounds(bids, game.dealer + bids.len() - game.hand_called_by(seat))
    }

    /// [`Convention::shown_bounds`], found afresh from the meaning of each
    /// earlier bid.
    pub(super) fn shown_bounds_unmemoised(
        &self,
        history: &[Bid],
        offset: usize,
    ) -> (HandValuation, HandValuation) {
        let shown = self.shown_with(history, offset, true, Convention::stated);
        (shown.min, shown.max)
    }

    /// The bounds that the table's entries state of the hand of the next
    /// bidder in each of its earlier calls (`stated`), oldest first.
    pub(super) fn own_calls(&self, history: &[Bid]) -> Vec<(HandValuation, HandValuation)> {
        let n = history.len();
        (0..n).filter(|i| (n - i).is_multiple_of(4)).filter_map(|i| self.refine(&history[..=i]).and_then(|c| c.stated())).collect()
    }

    /// The mean and standard deviation of the points of the hands that make
    /// the last bid of the judgement's that the player `offset` seats before
    /// the next bidder has made, if any (`compete::Situation::points`).  The
    /// told judgement counts that player by them.
    pub(super) fn judged_points(&self, history: &[Bid], offset: usize) -> Option<(f64, f64)> {
        let n = history.len();
        (0..n).rev().filter(|i| (n - i) % 4 == offset).find_map(|i| match self.refine(&history[..=i])? {
            Convention::Judging { call, situation, .. } => situation.points(call),
            _ => None,
        })
    }

    /// The invitation that the last bid of `bids` makes, where the judgement
    /// reads it as one.
    fn invitation_by(&self, bids: &[Bid]) -> Option<compete::Invitation> {
        match self.refine(bids)? {
            Convention::Judging { call, situation, .. } => situation.invitation_by(call),
            _ => None,
        }
    }

    /// A sentence on what `who` has shown with their bids, if they have bid
    /// anything but pass, or are partner.
    fn what_was_shown(&self, history: &[Bid], who: &str, offset: usize) -> Option<Text> {
        let shown = self.shown(history, offset);
        let first_bid = shown.bids.iter().position(|&(_, b)| b != Bid::Pass);
        if first_bid.is_none() && (offset != 2 || shown.bids.is_empty()) {
            return None;
        }
        let opening = history.iter().position(|&b| b != Bid::Pass);
        let said: Vec<Text> = shown
            .bids
            .iter()
            .enumerate()
            // A pass after a real bid says little.
            .filter(|&(j, &(_, b))| b != Bid::Pass || first_bid.is_none_or(|f| j < f))
            .map(|(_, &(i, bid))| match bid {
                Bid::Pass => Text::from("passed"),
                Bid::Double => Text::from("doubled"),
                Bid::Redouble => Text::from("redoubled"),
                _ if Some(i) == opening => Text::from("opened") + bid,
                _ => match self.invitation_by(&history[..=i]) {
                    Some(invitation) => Text::from("bid") + bid + "to invite" + invitation.game,
                    None => Text::from("bid") + bid,
                },
            })
            .collect();
        let several = said.len() > 1;
        let features = describe(&shown.min, &shown.max);
        let said = Text::from(who) + then(said);
        Some(
            if features.is_empty() {
                said
            } else if several {
                said + ", which together show" + phrases(features)
            } else {
                said + ", showing" + phrases(features)
            }
            .sentence(),
        )
    }
}

/// What a player has shown with their bids, as bounds combined from the
/// table entries for each bid.  This is everything the advice knows about the
/// other hands, so it is the place for a better estimate, such as one drawn
/// from deals simulated to fit the whole auction.
#[derive(Clone)]
struct Shown {
    /// Their bids, with where each sits in the auction.
    bids: Vec<(usize, Bid)>,
    min: HandValuation,
    max: HandValuation,
}

impl Shown {
    /// The range partner has shown on `m`.  Points count whichever kind they
    /// promised, long or suit high card points too.
    fn range(&self, m: Measure) -> (u8, u8) {
        match m {
            Measure::Hcp => (most_points(&self.min).0, Measure::POINTS.iter().map(|m| m.of(&self.max)).min().expect("seven counts")),
            _ => (m.of(&self.min), m.of(&self.max)),
        }
    }
}

/// A bid the convention understands, measured against the hand.
struct Candidate {
    bid: Bid,
    /// What the bid means, adjusted for earlier bids.
    meaning: Convention,
    /// For a bid that fits the hand, the position in the table of the entry
    /// that the robot uses, where a lower one is preferred.
    rank: Option<usize>,
    /// The bounds the hand misses, each with what the hand has.
    misses: Text,
    /// How far the hand is from fitting, to find the closest misses.
    distance: u32,
    strain: Strain,
    /// For a call of the competitive judgement, what it weighs.
    judged: Option<Text>,
    /// For a call of the competitive judgement, the IMPs it expects to gain
    /// over passing.  The advice uses it to order calls, and never says it.
    merit: Option<f64>,
}

impl Candidate {
    /// `cueing` says what the judgement asks of a hand before the first cue
    /// bid of an exchange ([`compete::cueing_needs`]), and is `None` for a
    /// later cue, which the judgement does not gate; it is asked only for a
    /// cue that the hand fits but the robot would not make.
    fn new(bid: Bid, meaning: Convention, hand: &super::Hand, rank: Option<usize>, cueing: impl FnOnce() -> Option<&'static str>) -> Self {
        let (min, _) = meaning.bounds();
        let (misses, distance) = closest_misses(&meaning, hand);
        let gated = (rank.is_none() && meaning.is_cue() && distance == 0).then(cueing).flatten();
        let (misses, distance) = match gated {
            Some(needs) => (Text::from(needs), 1),
            None => (and(misses.into_iter().map(Miss::text)), distance),
        };
        let (judged, merit) = match &meaning {
            Convention::Judging { call, situation, .. } => {
                let weighed = situation.weigh(hand);
                let merit = weighed.iter().find(|w| w.call == *call).map(|w| w.score);
                (judged_text(*call, situation, hand, rank.is_some(), &weighed), merit)
            }
            _ => (None, None),
        };
        Candidate {
            bid,
            rank,
            misses,
            distance,
            strain: Strain::of(bid, &min),
            meaning,
            judged,
            merit,
        }
    }

    /// Does the hand fit this bid?
    fn fits(&self) -> bool {
        self.rank.is_some()
    }

    /// Does the bid have a name of a convention that a player knows?  A call of
    /// the competitive judgement does not: it is only how the robot chooses.
    fn named(&self) -> bool {
        !matches!(self.meaning, Convention::Judging { the_name: super::JUDGEMENT, .. })
    }

    /// The bid's name, and its description if it has one.
    fn title(&self) -> Text {
        match &self.meaning {
            Convention::Simple {
                the_name,
                the_description,
                ..
            }
            | Convention::Rule {
                the_name,
                the_description,
                ..
            } => {
                let d = the_description.as_str();
                let name = Text::from(*the_name);
                if d.is_empty() || d == *the_name {
                    name
                } else {
                    name + " (" + Raw(the_description.clone()) + ")"
                }
            }
            c => Text::from(c.the_name()),
        }
    }

    /// Why the robot makes this bid, which fits the hand.
    fn reason(&self, hand: &super::Hand) -> Text {
        if let Some(judged) = &self.judged {
            return judged.clone().capitalized() + ".";
        }
        let (min, max) = self.meaning.bounds();
        let mut features = describe(&min, &max);
        features.extend(fitting_shape(&self.meaning, hand));
        let mut reason = Text::new();
        if !features.is_empty() {
            reason += Text::from("It shows") + phrases(features) + ".";
        }
        reason += place_in_range(&min, &max, hand);
        match self.meaning.is_forcing() {
            Forcing::Forcing => reason += "Partner must bid again.",
            Forcing::GameForcing => reason += "It commits you both to game.",
            _ => {}
        }
        reason
    }

    /// How this bid compares with the one the robot would make.
    fn comparison(&self, chosen: Option<&Candidate>) -> Line {
        // What starts the line: the name and a colon, if the bid has a name.
        let lead = if self.named() { self.title() + ":" } else { Text::new() };
        let text = match (chosen, &self.judged) {
            (Some(chosen), _) if self.fits() => {
                lead + "also fits, but the system prefers" + chosen.bid + "."
            }
            (None, _) if self.fits() => lead + "fits.",
            (_, Some(judged)) => lead + judged.clone() + ".",
            // The hand misses no bound, yet the robot would not make the bid,
            // as with a call that only the judgement weighs and it does not.
            _ if self.misses.is_empty() => (lead + "not a bid the system makes with this hand.").capitalized(),
            _ => lead + "needs" + self.misses.clone() + ".",
        };
        Line {
            bid: self.bid,
            text,
        }
    }
}

/// What a bid is about, to group bids that are about the same thing.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Strain {
    Suit(Suit),
    Notrump,
    Double,
    /// An artificial bid that shows no suit, such as Stayman.
    Other,
    Pass,
}

impl Strain {
    /// What a bid with lower bounds `min` is about.  A suit bid that asks for
    /// a card or more of its suit is about that suit.  Otherwise a bid is
    /// about the longest suit it asks for, if that is three or more cards, so
    /// that a transfer counts as the suit it shows.  A suit bid that shows no
    /// suit, such as Stayman, is about something else.
    fn of(bid: Bid, min: &HandValuation) -> Self {
        let own = match bid {
            Bid::Pass => return Strain::Pass,
            Bid::Double | Bid::Redouble => return Strain::Double,
            Bid::Suit(_, suit) => Some(suit),
            Bid::NT(_) => None,
        };
        match own {
            Some(suit) if min.length[suit] > 0 => return Strain::Suit(suit),
            _ => {}
        }
        let longest = Suit::ALL
            .iter()
            .copied()
            .max_by_key(|&s| min.length[s])
            .unwrap();
        if min.length[longest] >= 3 {
            Strain::Suit(longest)
        } else if own.is_some() {
            Strain::Other
        } else {
            Strain::Notrump
        }
    }
    /// Every strain, spades first as on a convention card.
    fn all() -> impl Iterator<Item = Strain> {
        let suits = Suit::ALL.iter().rev().map(|&s| Strain::Suit(s));
        suits.chain(
            [Strain::Notrump, Strain::Double, Strain::Other, Strain::Pass]
                .iter()
                .copied(),
        )
    }
    /// The heading for bids about this strain.
    fn label(self) -> Text {
        match self {
            Strain::Suit(suit) => Symbol(suit).into(),
            Strain::Notrump => "NT".into(),
            Strain::Double => "X".into(),
            Strain::Other => "Other".into(),
            Strain::Pass => "Pass".into(),
        }
    }
}

/// One of the bounds in a `HandValuation`.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Measure {
    Length(Suit),
    Hcp,
    Lhcp,
    Shcp,
    /// Suit high card points in the suit.
    ShcpIn(Suit),
    Losers,
    Aces,
    Kings,
    HcpIn(Suit),
    HcpOutside(Suit),
    AceIn(Suit),
    KingIn(Suit),
    QueenIn(Suit),
    /// The ace of the suit or a void in it.
    FirstRound(Suit),
    /// The king of the suit or a singleton in it, or first-round control.
    SecondRound(Suit),
    /// The key cards with the suit as trumps: the four aces and its king.
    Keycards(Suit),
}

impl Measure {
    /// The ways of counting the strength of the whole hand, plain high card
    /// points first and the suits from spades down.
    const POINTS: [Measure; 7] = [
        Measure::Hcp,
        Measure::Lhcp,
        Measure::Shcp,
        Measure::ShcpIn(Suit::Spades),
        Measure::ShcpIn(Suit::Hearts),
        Measure::ShcpIn(Suit::Diamonds),
        Measure::ShcpIn(Suit::Clubs),
    ];

    /// Every measure, in the order the advice mentions them.
    fn all() -> impl Iterator<Item = Measure> {
        let suits = || Suit::ALL.iter().rev().copied();
        suits()
            .map(Measure::Length)
            .chain(
                [
                    Measure::Hcp,
                    Measure::Lhcp,
                    Measure::Shcp,
                    Measure::Losers,
                    Measure::Aces,
                    Measure::Kings,
                ]
                .iter()
                .copied(),
            )
            .chain(suits().map(Measure::ShcpIn))
            .chain(suits().map(Measure::HcpIn))
            .chain(suits().map(Measure::HcpOutside))
            .chain(suits().map(Measure::FirstRound))
            .chain(suits().map(Measure::SecondRound))
            .chain(suits().map(Measure::AceIn))
            .chain(suits().map(Measure::KingIn))
            .chain(suits().map(Measure::QueenIn))
            .chain(suits().map(Measure::Keycards))
    }
    fn of(self, v: &HandValuation) -> u8 {
        match self {
            Measure::Length(suit) => v.length[suit],
            Measure::Hcp => v.hcp,
            Measure::Lhcp => v.lhcp,
            // Whole points, rounded down, as bounds compare them.
            Measure::Shcp => v.shcp2 / 2,
            Measure::ShcpIn(suit) => v.shcp_in[suit],
            Measure::Losers => v.nltc2,
            Measure::Aces => v.aces,
            Measure::Kings => v.kings,
            Measure::HcpIn(suit) => v.hcp_in_suit[suit],
            Measure::HcpOutside(suit) => v.hcp_outside_suit[suit],
            Measure::AceIn(suit) => v.ace_in_suit[suit],
            Measure::KingIn(suit) => v.king_in_suit[suit],
            Measure::QueenIn(suit) => v.queen_in_suit[suit],
            Measure::FirstRound(suit) => v.first_round_control[suit],
            Measure::SecondRound(suit) => v.second_round_control[suit],
            Measure::Keycards(suit) => v.keycards[suit],
        }
    }
    /// The value that means no upper bound.
    fn limit(self) -> u8 {
        self.of(&HandValuation::MAX)
    }
    /// A value of this measure as an `Amount` for a quantity.
    fn quantity(self, value: u8) -> Amount {
        match self {
            // The loser count is stored doubled, so it is a number of halves.
            Measure::Losers => Amount::halves(value.into()),
            _ => Amount::from(value),
        }
    }
    /// A value of this measure as a number of cards, points or losers, as in
    /// "7" or "6½".
    fn amount(self, value: u8) -> String {
        self.quantity(value).to_string()
    }
    /// What this measure counts, as in "high card points in spades".
    fn noun(self) -> Text {
        self.noun_calling(&|_| None)
    }
    /// What this measure counts, where `called` has other words for some
    /// suits, as in "cards in partner's suit".
    fn noun_calling(self, called: Called) -> Text {
        let suit = |suit: Suit| called(suit).map_or(Text::from(suit), Text::from);
        match self {
            Measure::Length(s) => match called(s) {
                Some(name) => Text::from(CARD) + "in" + name,
                None => s.into(),
            },
            Measure::Hcp => HCP.into(),
            Measure::Lhcp => LHCP.into(),
            Measure::Shcp => Text::from(SHCP) + "in the longest suit",
            Measure::ShcpIn(s) => Text::from(SHCP) + "in" + suit(s),
            Measure::Losers => LOSER.into(),
            Measure::Aces => ACE.into(),
            Measure::Kings => KING.into(),
            Measure::HcpIn(s) => Text::from(HCP) + "in" + suit(s),
            Measure::HcpOutside(s) => Text::from(HCP) + "outside" + suit(s),
            Measure::AceIn(s) => Text::from(ACE) + "of" + suit(s),
            Measure::KingIn(s) => Text::from(KING) + "of" + suit(s),
            Measure::QueenIn(s) => Text::from(Word::noun("queen", "queens")) + "of" + suit(s),
            Measure::FirstRound(s) => Text::from("first-round control of") + suit(s),
            Measure::SecondRound(s) => Text::from("second-round control of") + suit(s),
            Measure::Keycards(s) => Text::from(KEY_CARD) + "with" + suit(s) + "as trumps",
        }
    }
    /// Is this measure a yes or no, 0 or 1, about a suit, such as whether the
    /// hand has its ace?
    fn is_flag(self) -> bool {
        self.limit() == 1
    }
    /// Is this the card of a suit, which a bound names with "the"?
    fn is_card(self) -> bool {
        matches!(self, Measure::AceIn(_) | Measure::KingIn(_) | Measure::QueenIn(_))
    }
    /// Is this one of the ways of counting the strength of the whole hand?
    fn is_points(self) -> bool {
        Measure::POINTS.contains(&self)
    }
    /// How much one card or point of this measure counts when looking for
    /// the bid that the hand comes closest to.
    fn weight(self) -> u32 {
        match self {
            Measure::Length(_) => 3,
            _ => 1,
        }
    }
}

/// The bounds on one measure, as in "5+ spades" or "6–9 high card points".
#[derive(Clone, Copy)]
pub(super) struct Bound {
    m: Measure,
    min: u8,
    max: u8,
}

impl Bound {
    /// The bounds `min..=max` on `m`, unless they bound nothing.
    fn new(m: Measure, min: u8, max: u8) -> Option<Self> {
        if min == 0 && max >= m.limit() {
            None
        } else {
            Some(Bound { m, min, max })
        }
    }
    /// At least `min` of `m`.
    fn at_least(m: Measure, min: u8) -> Option<Self> {
        Bound::new(m, min, m.limit())
    }
    /// The bounds in words, as in "5+ spades" or "at most 1 loser".
    fn text(self) -> Text {
        self.text_calling(&|_| None)
    }
    /// The bounds in words, where `called` has other words for some suits.
    fn text_calling(self, called: Called) -> Text {
        let Bound { m, min, max } = self;
        let noun = || m.noun_calling(called);
        // A yes or no says what the hand has, or that it has none of it.
        if m.is_flag() {
            return match (min, m.is_card()) {
                (0, _) => Text::from("no") + noun(),
                (_, true) => Text::from("the") + noun(),
                (_, false) => noun(),
            };
        }
        // Every hand has exactly 13 cards, but there are more points than the
        // most that a bound can ask for.
        if max >= m.limit() && (min != max || m.is_points()) {
            at_least(m.quantity(min), noun())
        } else {
            between(m.quantity(min), m.quantity(max), noun())
        }
    }
}

/// Something a bid's bounds ask for.
#[derive(Clone, Copy)]
pub(super) enum Feature {
    Bound(Bound),
    Shape(ShapeRule),
}

impl Feature {
    pub(super) fn text(self) -> Text {
        self.text_calling(&|_| None)
    }
    /// The feature in words, where `called` has other words for some suits,
    /// as in "the suit bid", so that one text can be about several auctions.
    pub(super) fn text_calling(self, called: Called) -> Text {
        let suit = |suit: Suit| called(suit).map_or(Text::from(suit), Text::from);
        match self {
            Feature::Shape(ShapeRule::Balanced) => Text::from("a balanced hand"),
            Feature::Bound(b) => b.text_calling(called),
            Feature::Shape(ShapeRule::AtLeastAsLong(a, b)) => {
                suit(a) + "at least as long as" + suit(b)
            }
            Feature::Shape(ShapeRule::Longer(a, b)) => suit(a) + "longer than" + suit(b),
        }
    }
}

/// Other words for a suit, for those that have them.
pub(super) type Called<'a> = &'a dyn Fn(Suit) -> Option<&'static str>;

/// The features as a list, as in "a balanced hand and 18–19 high card points".
pub(super) fn phrases(features: Vec<Feature>) -> Text {
    and(features.into_iter().map(Feature::text))
}

/// Something a hand lacks for a bid, with what it has.
struct Miss {
    feature: Feature,
    /// The measure and amount the hand has, if that is worth saying.
    have: Option<(Measure, u8)>,
}

impl Miss {
    fn text(self) -> Text {
        match self.have {
            Some((m, have)) => {
                self.feature.text() + " (" + (you() + Word::HAS + m.amount(have)) + ")"
            }
            None => self.feature.text(),
        }
    }
}

/// Do these bounds ask for a balanced hand?
fn is_balanced(min: &HandValuation, max: &HandValuation) -> bool {
    Suit::ALL
        .iter()
        .all(|&s| min.length[s] >= 2 && max.length[s] <= 5)
}

/// The bounds on suit lengths beyond those of a balanced hand.
fn beyond_balanced(min: u8, max: u8) -> (u8, u8) {
    (
        if min == 2 { 0 } else { min },
        if max == 5 { 13 } else { max },
    )
}

/// What the bounds `min..=max` ask for that is worth mentioning.
pub(super) fn describe(min: &HandValuation, max: &HandValuation) -> Vec<Feature> {
    let balanced = is_balanced(min, max);
    let mut features = Vec::new();
    if balanced {
        features.push(Feature::Shape(ShapeRule::Balanced));
    }
    let mut counted_points = false;
    for m in Measure::all() {
        let (mut lo, mut hi) = (m.of(min), m.of(max));
        match m {
            Measure::Length(_) if balanced => (lo, hi) = beyond_balanced(lo, hi),
            // A limit of five or more cards in a suit the bid doesn't ask
            // for only breaks a tie with another bid.
            Measure::Length(_) if lo == 0 && hi >= 5 => hi = m.limit(),
            // One way of counting points is enough to say how strong a hand is.
            _ if m.is_points() && counted_points => continue,
            _ => {}
        }
        if let Some(b) = Bound::new(m, lo, hi) {
            counted_points |= m.is_points();
            features.push(Feature::Bound(b));
        }
    }
    features
}

/// What the bounds `min..=max` ask for that `hand` misses, and how far it is
/// from fitting.
fn misses(min: &HandValuation, max: &HandValuation, hand: &HandValuation) -> (Vec<Miss>, u32) {
    let balanced = is_balanced(min, max);
    let mut misses = Vec::new();
    let mut distance = 0;
    if balanced && !ShapeRule::Balanced.holds(hand) {
        misses.push(Miss {
            feature: Feature::Shape(ShapeRule::Balanced),
            have: None,
        });
        distance += 3;
    }
    let mut counted_points = false;
    for m in Measure::all() {
        let (mut lo, mut hi) = (m.of(min), m.of(max));
        if let (Measure::Length(_), true) = (m, balanced) {
            (lo, hi) = beyond_balanced(lo, hi);
        }
        let have = m.of(hand);
        if have < lo || have > hi {
            distance += m.weight() * (lo.saturating_sub(have) + have.saturating_sub(hi)) as u32;
            if m.is_points() && std::mem::replace(&mut counted_points, true) {
                continue;
            }
            misses.push(Miss {
                feature: Feature::Bound(Bound {
                    m,
                    min: lo,
                    max: hi,
                }),
                // "You have 0" says nothing of a yes or no.
                have: (!m.is_flag()).then_some((m, have)),
            });
        }
    }
    (misses, distance)
}

/// The bounds and shape rules of `fit` that `hand` misses, and how far it is
/// from fitting.
fn fit_misses(fit: &Fit, hand: &HandValuation) -> (Vec<Miss>, u32) {
    let (mut misses, mut distance) = self::misses(&fit.min, &fit.max, hand);
    // `misses` already asks for a balanced hand when the bounds do.
    let balanced = is_balanced(&fit.min, &fit.max);
    for &rule in fit
        .shape
        .iter()
        .filter(|&&r| !r.holds(hand) && !(balanced && r == ShapeRule::Balanced))
    {
        misses.push(Miss {
            feature: Feature::Shape(rule),
            have: None,
        });
        distance += 3;
    }
    (misses, distance)
}

/// What `hand` misses of the way of fitting `meaning` that it comes closest
/// to, and how far it is from fitting that way.
fn closest_misses(meaning: &Convention, hand: &HandValuation) -> (Vec<Miss>, u32) {
    match meaning {
        Convention::Rule { fits, .. } => fits
            .iter()
            .map(|f| fit_misses(f, hand))
            .min_by_key(|&(_, distance)| distance)
            .unwrap_or_default(),
        Convention::Either(options) => options
            .iter()
            .map(|c| closest_misses(c, hand))
            .min_by_key(|&(_, distance)| distance)
            .unwrap_or_default(),
        c => {
            let (min, max) = c.bounds();
            misses(&min, &max, hand)
        }
    }
}

/// How a score in IMPs compares with `baseline`, in words: only whether it
/// beats it, not by how many IMPs, since a player cannot use the numbers.
fn versus(score: f64, baseline: Text) -> Text {
    if score.abs() < WORTH_A_LOOK {
        Text::from("about as good as") + baseline
    } else {
        Text::from(if score > 0.0 { "better than" } else { "worse than" }) + baseline
    }
}

/// [`versus`] passing.
fn versus_passing(score: f64) -> Text {
    versus(score, Text::from("passing"))
}

/// What passing after `history` does, where it ends the auction: after two
/// passes, the contract it leaves, with whose it is.
fn passing_out(history: &[Bid]) -> Option<Text> {
    let n = history.len();
    if n < 3 || !history.ends_with(&[Bid::Pass, Bid::Pass]) || history[n - 3] == Bid::Pass {
        return None;
    }
    let last = history.iter().rposition(|b| b.is_contract())?;
    let whose = match (n - last) % 4 {
        0 => "your",
        2 => "partner's",
        _ => "their",
    };
    let doubled = match history[last + 1..].iter().rfind(|b| matches!(b, Bid::Double | Bid::Redouble)) {
        Some(Bid::Redouble) => " redoubled",
        Some(_) => " doubled",
        None => "",
    };
    Some(Text::from("No bid fits your hand, and passing ends the auction in") + whose + history[last] + doubled + ".")
}

/// Who is vulnerable, by whether our side is and whether theirs is, where it
/// changes the robot's call: `without` is the call it would make with nobody
/// vulnerable, and `robots` its call here, where the suggestion is not.
fn vulnerability_text(us: bool, them: bool, robots: Option<Bid>, without: Bid) -> Option<Text> {
    let who = match (us, them) {
        (false, false) => return None,
        (true, false) => "You are vulnerable and they are not",
        (false, true) => "They are vulnerable and you are not",
        (true, true) => "Both sides are vulnerable",
    };
    // A call as the verb that makes it.
    let make = |call: Bid| match call {
        Bid::Pass => Text::from("pass"),
        Bid::Double => Text::from("double"),
        Bid::Redouble => Text::from("redouble"),
        bid => Text::from("bid") + bid,
    };
    Some(match robots {
        None => Text::from(who) + ": with nobody vulnerable, the robot would" + make(without) + "instead.",
        Some(robot) => Text::from(who) + ": the robot would" + make(robot) + "here, where with nobody vulnerable it would" + make(without) + ".",
    })
}

/// A chance, as a whole percentage.
fn percent(chance: f64) -> String {
    format!("{:.0}%", 100.0 * chance)
}

/// Whose is the contract that stands, which passing leaves: partner's or
/// the opponents'.
fn whose(situation: &compete::Situation) -> &'static str {
    if situation.standing_is_ours() { "partner's" } else { "their" }
}

/// What the competitive judgement weighs for `call` in its `situation` with
/// `hand`, or nothing for a call that it does not weigh.  For a bid: the
/// chance that its contract makes and whether it beats passing; with `full`,
/// for the bid that the hand makes, also partner's likely high-card points, the count and the threshold that the chance
/// comes from (in response to partner's judged bid, the count alone, over
/// the hands that partner bids it with), the contract that passing leaves, and the
/// parts of the count without which the hand would call otherwise.  For the
/// judgement's ask, how often the contract placed after the answer
/// makes, and what it gains.  For a pass, how often the contract that
/// passing leaves makes.
fn judged_text(call: Bid, situation: &compete::Situation, hand: &super::Hand, full: bool, weighed: &[compete::Weighed]) -> Option<Text> {
    let pass = &weighed[0];
    let theirs = if situation.forces_them() {
        // Their forcing bid is not where passing leaves them.
        Text::from("their") + pass.contract + "forces their partner to bid again"
    } else {
        Text::from(whose(situation)) + pass.contract + "would make about" + percent(pass.chance)
    };
    // A penalty double leaves their contract in, doubled, and is weighed by
    // our defence, counted with partner at the least that the calls show.
    if call == Bid::Double {
        let w = weighed.iter().find(|w| w.call == call)?;
        let gain = Text::from("doubling is") + versus_passing(w.score);
        // After a redouble, their part-score is doubled by its count.
        let Some((own, partner, quick, defence)) = situation.double_defence(hand) else {
            return Some(Text::from("Their") + w.contract + "would make about" + percent(w.chance) + "," + gain);
        };
        let own = match compete::trump(w.contract) {
            Some(suit) => Text::from(own) + "SHCP in" + suit,
            None => Text::from(own) + "high card points",
        };
        let partner = format!("at least {partner:.0} high card points from partner");
        let quick = format!("{quick} quick trick{}", if quick == 1 { "" } else { "s" });
        let counted = Text::from("You count") + format!("{defence:.0}") + "defence points (" + own + "," + partner + "and" + quick + ")";
        // Counted with partner at the least, their contract makes more
        // often than over all of partner's hands, as the pass line has it.
        return Some(counted + ", against which, if partner has no more, their" + w.contract + "would make about" + percent(w.chance) + "," + gain);
    }
    // An invitation of partner's is answered by its rule, not by the IMPs.
    if let Some(invitation) = situation.invited() {
        let what = if call == Bid::Pass {
            // Said in a sentence after the rule, or as the pass line's own.
            if full { theirs.capitalized() } else { theirs }
        } else {
            let w = weighed.iter().find(|w| w.call == call)?;
            Text::from(call) + "makes about" + percent(w.chance)
        };
        // A hand's own count is its suit high card points in the trump
        // suit (unrounded), or at notrump its high card points.
        let noun = own_count_noun(invitation.strain);
        let have = super::points_formula::own_count(hand, invitation.strain);
        let rule = Text::from("Partner's raise invites game: bid it with")
            + at_least(halves(invitation.threshold), noun.clone())
            + ", the middle of what you might hold; you have"
            + count(halves(have), noun)
            + ".";
        return Some(if full { rule + what } else { what });
    }
    if call == Bid::Pass {
        return Some(theirs);
    }
    let w = weighed.iter().find(|w| w.call == call)?;
    // A slam or an ask after a cue bid is weighed against signing off in
    // game, and anything else against passing, which the pass line tells.
    let ask = situation.ask_by(call);
    // Over partner's sign-off, passing it is the pass line.
    let signoff = situation.cue_signoff()
        .filter(|&game| game != Bid::Pass && (ask.is_some() || compete::is_slam(call)))
        .and_then(|game| weighed.iter().find(|w| w.call == game));
    // A slam is weighed against the contract below it in its strain, as the
    // judgement weighs it: a small slam against the game, a grand slam
    // against the small slam.
    let below = compete::is_slam(call)
        .then(|| weighed.iter().find(|b| b.call == below_slam(call)))
        .flatten();
    let verdict = match (signoff, below) {
        (Some(game), _) => versus(w.score - game.score, Text::from("signing off in") + game.contract),
        (None, Some(below)) => versus(w.score - below.score, Text::from(below.call)),
        (None, None) => versus_passing(w.score),
    };
    // Where partner's bid forces the seat to bid, passing is no choice, and
    // a bid is not said to be better or worse than it.
    let compared = signoff.is_some() || below.is_some() || !situation.is_forced();
    let invitation = situation.invitation_by(call);
    // The ask is no contract: what it is worth is the contract placed after
    // each answer, against the hands of partner's that give it.
    if let Some(ask) = ask {
        let what = match ask.trumps {
            Some(trumps) if ask.counts_key_cards() => format!("asks for {} in {} ({})", ask.what(), trumps.name(), ask.name()),
            _ => format!("asks for {} ({})", ask.what(), ask.name()),
        };
        let asks = Text::from(what) + "; placed after the answer, the contract makes about" + percent(w.chance) + "," + verdict;
        if !full {
            return Some(asks);
        }
        let placed = Text::from("After each answer you would place the contract against the hands that partner gives that answer with:");
        // The contracts that the ask may place, as the robot places them;
        // with no suit agreed, in any suit, which is too long to list.
        let placed = match (ask.trumps, ask.is_gerber()) {
            (Some(_), _) => placed + "in" + or(ask.continuations(0)),
            (None, true) => placed + "in" + Bid::NT(4) + ", or six or seven of a suit or notrump",
            (None, false) => placed + "in five of a suit, or six or seven of a suit or notrump",
        };
        let comparison = signoff.map_or(theirs, |game| {
            Text::from(game.contract) + "would make about" + percent(game.chance)
        });
        return Some(
            partner_holds(situation, hand, call)
                + ask.bid()
                + asks
                + ", where"
                + comparison
                + "."
                + placed,
        );
    }
    // Over their game, the bid has to be good with partner weak and with
    // partner strong, and what most likely happens with each is told where
    // the two differ: whether our contract makes, and whether theirs would.
    let story = |end: &compete::End| Some((end.made_by? >= 0, end.theirs >= 0.5));
    let ends = w.ends.as_ref().filter(|[weak, strong]| story(weak).is_some() && story(weak) != story(strong));
    let told = ends.map(|[weak, strong]| {
        let end = |end: &compete::End, partner: Text| {
            let made_by = end.made_by.unwrap_or(0);
            let ours = if made_by >= 0 {
                Text::from("your") + call + "should make"
            } else {
                let down = match -made_by {
                    1 => "one".to_string(),
                    2 => "two".to_string(),
                    3 => "three".to_string(),
                    n => n.to_string(),
                };
                Text::from("your") + call + format!("would likely go down {down}")
            };
            let theirs = match (made_by >= 0, end.theirs >= 0.5) {
                (true, true) => Text::from("so would their") + pass.contract,
                (true, false) => Text::from("their") + pass.contract + "would go down",
                (false, true) => Text::from("their") + pass.contract + "would make",
                (false, false) => Text::from("their") + pass.contract + "would go down too",
            };
            let but = if made_by < 0 && end.theirs >= 0.5 { ", but" } else { ", and" };
            let still = if made_by < 0 && end.score.round() > 0.0 { "still" } else { "" };
            Text::from("If partner has") + partner + "," + ours + but + theirs + ":" + still + versus_passing(end.score)
        };
        end(strong, Text::from(format!("about {:.0} high card points", strong.partner))) + "." + end(weak, Text::from(format!("about {:.0}", weak.partner)))
    });
    if !full {
        let made = match &invitation {
            // What partner needs to go on, as the invitation's own rule says.
            Some(invitation) => {
                Text::from("invites")
                    + invitation.game
                    + ", which partner bids with"
                    + at_least(halves(invitation.threshold), own_count_noun(invitation.strain))
            }
            None => Text::from("makes about") + percent(w.chance),
        };
        return Some(match told {
            Some(told) => made + "." + told,
            None if compared => made + "," + verdict,
            None => made,
        });
    }
    if let Some(game) = signoff {
        return Some(
            Text::from("The side suits are controlled. The slam makes about")
                + percent(w.chance) + "," + verdict + ", where"
                + game.contract + "would make about" + percent(game.chance),
        );
    }
    let threshold = situation.likely_threshold(hand, call)?;
    let partner = partner_holds(situation, hand, call);
    // In response, the count is the mean over partner's hands, whose fits
    // differ, so it has no one threshold to give.
    let (counted, whose_threshold) = if situation.responding_to().is_some() {
        (format!("Opposite the hands that partner bids that with, yours count about {} for", half_points(w.count)), String::new())
    } else {
        // A slam is counted for slams, on lines of its own.
        let counts = if compete::is_slam(call) { "counts for slams" } else { "counts" };
        (format!("With your hand that {counts} {} for", half_points(w.count)), format!(", whose threshold is {threshold}"))
    };
    let mut text = partner
        + counted
        + call
        + format!("{whose_threshold}: it makes about {}, where", percent(w.chance))
        + theirs;
    // The parts of the count that made the choice, by the call that the
    // hand would make without each.
    let deciding = situation.deciding(hand, call);
    let mut instead: Vec<Bid> = Vec::new();
    for &(_, otherwise) in &deciding {
        if !instead.contains(&otherwise) {
            instead.push(otherwise);
        }
    }
    let (standing, ours) = (pass.contract, situation.standing_is_ours());
    if let Some(invitation) = invitation {
        text = text + "." + invites_text(&invitation);
    }
    if let Some(told) = told {
        text = text + "." + told + "." + Text::from("Over their game a bid has to be good either way, and counts the lesser");
    }
    for otherwise in instead {
        let parts = deciding.iter().filter(|&&(_, b)| b == otherwise).map(|&(part, _)| {
            // A part that only the count for slams weighs adds nothing to a
            // lower call, so it is told by what it adds to the slam that it
            // keeps the hand from.
            let mut adds = situation.part(hand, part, call, true);
            if adds == 0.0 && compete::is_slam(otherwise) {
                adds = situation.part(hand, part, otherwise, true);
            }
            part_text(part, adds, situation.part(hand, part, standing, ours), ours.then_some(standing))
        });
        let call = if otherwise == Bid::Pass { Text::from("pass") } else { Text::from("bid") + otherwise };
        text = text + "." + Text::from("Without") + or(parts) + "you would" + call + "instead";
    }
    if let Some(people) = people_text(situation, hand, call) {
        text = text + "." + people;
    }
    Some(text)
}

/// The points of the nearest half, as an amount.
fn halves(points: f64) -> Amount {
    Amount::halves((2.0 * points).round() as i64)
}

/// What a hand's own count of points in `strain` is of: its suit high card
/// points there, or at notrump its high card points.
fn own_count_noun(strain: Option<Suit>) -> Text {
    strain.map_or(Measure::Hcp, Measure::ShcpIn).noun()
}

/// The count for people of `call` with `hand`, as a sentence's words: the
/// count from the middle of what partner has shown rather than over the
/// hands partner might hold, which a player can do at the table, with the
/// call's threshold and its chance by that count
/// (`compete::Situation::counted_as_told`).
fn people_text(situation: &compete::Situation, hand: &super::Hand, call: Bid) -> Option<Text> {
    use compete::trump;
    let (parts, threshold, chance) = situation.counted_as_told(hand, call)?;
    let strain = trump(call);
    let noun = own_count_noun(strain);
    let signed = |x: f64| if x < 0.0 { format!("−{}", half_points(-x)) } else { format!("+{}", half_points(x)) };
    let mut text = Text::from("Counting as a player can at the table, partner as the middle of what partner has shown: your")
        + count(halves(parts.own), noun)
        + format!(", partner's about {} high card points", half_points(parts.partner));
    if let Some(suit) = strain {
        let beyond = parts.partner_trumps.saturating_sub(2);
        if parts.beyond_two != 0.0 {
            let each = half_points(parts.beyond_two / f64::from(beyond));
            text += format!(", {} for partner's {} {}, {each} for each beyond two", signed(parts.beyond_two), parts.partner_trumps, suit.name());
        }
        if parts.short_of_six != 0.0 {
            text += format!(", {} as the fit is {} short of six", signed(-parts.short_of_six), 6u8.saturating_sub(parts.fit));
        }
    }
    if parts.short != 0.0 {
        text += format!(", {} for the short suits partner has shown", signed(parts.short));
    }
    if parts.controls != 0.0 {
        let why = if strain.is_some() { "for a first-round control that may be missing" } else { "for aces that may be missing" };
        text += format!(", {} {why}", signed(-parts.controls));
    }
    Some(text + format!(": {} against {} for", half_points(parts.total()), half_points(threshold)) + call + format!(", where it makes about {:.0}%", 100.0 * chance))
}

/// What an invitation asks of partner, as a player can follow it.
fn invites_text(invitation: &compete::Invitation) -> Text {
    Text::from("It invites") + invitation.game + "." + Text::from(invitation.asks())
}

/// The contract that the judgement weighs `slam` against: the game in its
/// strain for a small slam, the small slam for a grand slam.
fn below_slam(slam: Bid) -> Bid {
    match slam {
        Bid::Suit(7, suit) => Bid::Suit(6, suit),
        Bid::NT(7) => Bid::NT(6),
        _ => super::datagen::game_in(compete::trump(slam)),
    }
}

/// How many IMPs a call must lose to another, with partner held to what was
/// promised, for the advice to say that it relies on more.
const CLEAR_LOSS: f64 = 8.0;

/// What partner probably holds, for a `call`: the high card points, and where
/// the call relies on more than partner has promised, what that is: with
/// partner held to the promise, it would be clearly worse than what the
/// judgement would do instead ([`CLEAR_LOSS`]).
fn partner_holds(situation: &compete::Situation, hand: &super::Hand, call: Bid) -> Text {
    use compete::trump;
    use compete::Held;
    let likely_hcp = situation.partner_hcp(hand);
    let (promised_hcp, points) = most_points(situation.promised());
    // What partner probably has beyond what was promised.
    let mut beyond = Vec::new();
    if likely_hcp - f64::from(promised_hcp) >= 1.0 {
        beyond.push(Held::Points);
    }
    if let Some(suit) = trump(call) {
        if situation.likely(hand, suit) > situation.promised().length[suit] {
            beyond.push(Held::Length(suit));
        }
    }
    // The call relies on each that makes it a clear loss by itself, or else on
    // them all, if only together do they.
    let otherwise = |held: &[Held]| situation.if_partner_held(hand, held, call).filter(|&(_, loss)| loss >= CLEAR_LOSS).map(|(other, _)| other);
    let mut relies: Vec<(Held, Bid)> = beyond.iter().filter_map(|&held| Some((held, otherwise(&[held])?))).collect();
    let mut instead = relies.first().map(|&(_, other)| other);
    if beyond.len() > 1 && relies.len() != 1 {
        if let Some(other) = otherwise(&beyond) {
            if relies.is_empty() {
                relies = beyond.iter().map(|&held| (held, other)).collect();
            }
            instead = Some(other);
        }
    }
    let mut likely_items = vec![Text::from(format!("about {likely_hcp:.0} high card points"))];
    let mut promised_items = Vec::new();
    for &(held, _) in &relies {
        match held {
            Held::Points => promised_items.push((Amount::from(promised_hcp), points.noun())),
            Held::Length(suit) => {
                likely_items.push(situation.likely(hand, suit) * suit);
                promised_items.push((Amount::from(situation.promised().length[suit]), Text::from(suit)));
            }
        }
    }
    let mut text = Text::from("Partner probably holds") + and(likely_items);
    if let Some(instead) = instead {
        let call = if instead == Bid::Pass { Text::from("pass") } else { Text::from("bid") + instead };
        text = text + ", though" + (numbered("they", Number::Plural) + has_only("promised", promised_items)) + ".";
        text = text + "If they held only that, you would" + call + "instead";
    }
    text + "."
}

/// The most points that `least` promises in any count, and that count: the
/// first of [`Measure::POINTS`] where two promise as many.
fn most_points(least: &HandValuation) -> (u8, Measure) {
    let most = Measure::POINTS.iter().map(|m| m.of(least)).max().expect("seven counts");
    let count = Measure::POINTS.into_iter().find(|m| m.of(least) == most).expect("the most");
    (most, count)
}

/// A count to the nearest half point, as "25" or "25½".
fn half_points(count: f64) -> String {
    super::points_formula::in_eighths((count * 2.0).round() / 2.0)
}

/// A part of the count, with what it adds to ours, `ours`, and to the
/// count of the contract that passing leaves, `theirs`, where it adds
/// anything: the opponents' count of their contract, or when it is
/// `partners`, our count of it.
fn part_text(part: compete::Part, ours: f64, theirs: f64, partners: Option<Bid>) -> Text {
    let signed = |x: f64| if x >= 0.0 { format!("+{}", super::points_formula::in_eighths(x)) } else { format!("−{}", super::points_formula::in_eighths(-x)) };
    let what = match part {
        compete::Part::Short => "your short suits",
        compete::Part::PartnerTrumps => "partner's trumps beyond three",
        compete::Part::PartnerShort => "partner's shown short suit",
        compete::Part::Stack => "your side's stack of their trumps",
        compete::Part::Unprotected => "your unprotected honours",
        compete::Part::PartnerUnprotected => "partner's unprotected honours",
        compete::Part::Uncontrolled => "suits that neither of you controls",
        compete::Part::ShortFit => "the trumps your fit is short of six",
    };
    // Partner's contract is counted as ours is, so a part that adds the
    // same to both is said once.
    let says_theirs = theirs != 0.0 && !(partners.is_some() && theirs == ours);
    let ours = (ours != 0.0 || !says_theirs).then(|| signed(ours));
    let theirs = says_theirs.then(|| match partners {
        Some(_) => format!("{} for", signed(theirs)),
        None => format!("their count {}", signed(theirs)),
    });
    let text = Text::from(format!("{what} ({}", [ours, theirs].into_iter().flatten().collect::<Vec<_>>().join(", ")));
    match partners.filter(|_| says_theirs) {
        Some(contract) => text + contract + ")",
        None => text + ")",
    }
}

/// The shape rules of the way that `hand` fits `meaning`.
fn fitting_rules(meaning: &Convention, hand: &super::Hand) -> Vec<ShapeRule> {
    match meaning {
        Convention::Rule { fits, .. } => fits
            .iter()
            .find(|f| f.holds(hand))
            .map(|f| f.shape.clone())
            .unwrap_or_default(),
        Convention::Either(options) => options
            .iter()
            .find(|c| c.fits(hand))
            .map(|c| fitting_rules(c, hand))
            .unwrap_or_default(),
        _ => Vec::new(),
    }
}

/// The features for the shape rules of the way that `hand` fits `meaning`,
/// other than a balanced hand when `describe` says so already.
fn fitting_shape(meaning: &Convention, hand: &super::Hand) -> Vec<Feature> {
    let (min, max) = meaning.bounds();
    let balanced = is_balanced(&min, &max);
    fitting_rules(meaning, hand)
        .into_iter()
        .filter(|&r| !(balanced && r == ShapeRule::Balanced))
        .map(Feature::Shape)
        .collect()
}

/// Where the hand sits in the range of the first point count the bounds
/// limit on both sides, when it is near one end.
fn place_in_range(min: &HandValuation, max: &HandValuation, hand: &HandValuation) -> Option<Text> {
    let m = Measure::POINTS.into_iter().find(|m| m.of(min) > 0 && m.of(max) < m.limit())?;
    let (lo, hi, have) = (m.of(min), m.of(max), m.of(hand));
    let third = hi.saturating_sub(lo) / 3;
    let end = if have <= lo + third {
        "bottom"
    } else if have >= hi - third {
        "top"
    } else {
        return None;
    };
    Some(
        "Your" + count(m.quantity(have), m.noun()) + Word::IS + "near the" + end + "of that range.",
    )
}

/// The suit our side most likely plays in, as far as `hand` and what
/// partner has promised, `partner`, tell: the one with the most cards
/// between them, then a major, then the one with the most in the hand, then
/// the higher.
fn likely_trumps(hand: &HandValuation, partner: &HandValuation) -> Suit {
    let major = |suit: Suit| matches!(suit, Suit::Hearts | Suit::Spades);
    Suit::ALL.into_iter().max_by_key(|&suit| (hand.length[suit] + partner.length[suit], major(suit), hand.length[suit], suit as u8)).unwrap()
}

/// The hand's point counts and shape, with its suit high card points in the
/// suit we most likely play in.
fn hand_summary(hand: &HandValuation, partner: &HandValuation) -> Text {
    let s = |suit: Suit| Text::from(Length(hand.length[suit], suit));
    let trumps = likely_trumps(hand, partner);
    use Suit::*;
    Text::from("Your hand:")
        + hand.hcp
        + "HCP,"
        + hand.lhcp
        + "LHCP and"
        + hand.shcp_in[trumps]
        + "SHCP in"
        + trumps
        + ", with"
        + s(Spades)
        + s(Hearts)
        + s(Diamonds)
        + s(Clubs)
        + "."
}

/// The advice of `table` for `hand` after `bids`, as plain text.
#[cfg(test)]
fn advice_text(table: Convention, bids: &[Bid], hand: &str) -> String {
    use std::str::FromStr;
    let advice = table.advice(bids, Cards::from_str(hand).unwrap());
    format_as!(UTF8, advice).into_string()
}

/// Checks the SAYC advice for `hand` after `bids`, as plain text.
#[cfg(test)]
fn check(bids: &[Bid], hand: &str, expect: Expect) {
    let text = advice_text(Convention::sayc(), bids, hand);
    expect.assert_eq(text.trim_end());
}

#[test]
fn advice_after_a_one_spade_opening() {
    use crate::Bid::*;
    use bridge_deck::Suit::Spades;
    let one_spade = [Suit(1, Spades), Pass];
    // Toward 4♠, 2♠ tells partner about the spade fit, which 1NT would not.
    check(
        &one_spade,
        "S Q32 H KJ4 D J543 C 654",
        expect![[r#"
            Partner opened 1♠, showing 5+ spades and 13–21 long high card points.
            Your hand: 7 HCP, 7 LHCP and 7 SHCP in spades, with 3♠ 3♥ 4♦ 3♣.
            Together you have 20–28 high card points and 8+ spades.
            You should bid, since a pass would show at most 5 high card points (you have 7).
            Suggested: 2♠ Single raise (3+ card support). It shows 3+ spades and 6–10 suit high card points in spades. Your 7 suit high card points in spades are near the bottom of that range.
            ♠ 4♠ game: makes about 26%, worse than passing. After 2♠, partner bids it with 15+ high card points.
            ♠ 2NT Jacoby 2NT (4+ card support): needs 4+ spades (you have 3) and 13+ suit high card points in spades (you have 7).
            ♠ 3♠ Limit raise (3+ card support): needs 10–11 suit high card points in spades (you have 7).
            ♦ 2♦ Two-level response (New suit): needs 10+ high card points (you have 7).
            NT 3NT game: makes about 21%, worse than passing. After 2♠, partner bids it with 19+ high card points.
            NT 1NT Response (No fit and no suit to bid): also fits, but the system prefers 2♠.
            Other 2♣ Two-level response: needs 10+ high card points (you have 7)."#]],
    );
    check(
        &one_spade,
        "S 32 H 5432 D 432 C 5432",
        expect![[r#"
            Partner opened 1♠, showing 5+ spades and 13–21 long high card points.
            Your hand: 0 HCP, 0 LHCP and 0 SHCP in spades, with 2♠ 4♥ 3♦ 4♣.
            Together you have 13–21 high card points.
            Suggested: Pass Response pass. It shows at most 5 high card points.
            ♠ 2♠ Single raise (3+ card support): needs 3+ spades (you have 2) and 6–10 suit high card points in spades (you have 0).
            ♠ 3♠ Limit raise (3+ card support): needs 3+ spades (you have 2) and 10–11 suit high card points in spades (you have 0).
            ♥ 2♥ Two-level response (New suit): needs 5+ hearts (you have 4) and 10+ high card points (you have 0).
            NT 1NT Response (No fit and no suit to bid): needs 6–9 high card points (you have 0).
            Other 2♣ Two-level response: needs 10+ high card points (you have 0)."#]],
    );
}

#[test]
fn advice_after_one_notrump() {
    use crate::Bid::*;
    // A transfer is listed with the suit it shows.
    check(
        &[NT(1), Pass],
        "S KJ32 H Q432 D 32 C 432",
        expect![[r#"
            Partner opened 1NT, showing a balanced hand and 15–17 high card points.
            Your hand: 6 HCP, 6 LHCP and 7 SHCP in spades, with 4♠ 4♥ 2♦ 3♣.
            Together you have 21–23 high card points.
            Suggested: Pass Response pass (Too weak to invite). It shows at most 7 high card points.
            ♠ 2♥ Jacoby transfer (5+ spades): needs 5+ spades (you have 4).
            ♥ 2♦ Jacoby transfer (5+ hearts): needs 5+ hearts (you have 4).
            ♣ 3♣ Response (6+ cards, invitational): needs 6+ clubs (you have 3) and 8–9 high card points (you have 6).
            Other 2♣ Stayman (Asks for a 4 card major): needs 8+ high card points (you have 6).
            Other 2♠ Minor relay (Weak, with a 6+ card minor): needs 6+ clubs (you have 3)."#]],
    );
}

#[test]
fn advice_follows_every_seeded_auction() {
    use rayon::prelude::*;
    for system in super::BiddingSystem::ALL {
        let convention = system.convention();
        super::seeded_deals(system.convention(), 100).into_par_iter().for_each(|(_, hands, bids)| {
            for i in 0..bids.len() {
                let text =
                    format_as!(HTML, convention.advice(&bids[..i], hands[i % 4])).into_string();
                // The suggestion is the bid the robot made.
                let made =
                    format_as!(HTML, "Suggested: <strong>" bids[i] "</strong>").into_string();
                // The robot's hands fit what they have shown.
                assert!(!text.contains("does not fit what you have shown"), "{}", text);
                assert!(
                    text.contains(&made)
                        || (bids[i] == Bid::Pass && text.contains("robot would pass")),
                    "{} after {}:\n{}",
                    made,
                    super::bids_string(&bids[..i]),
                    text
                );
            }
        });
    }
}

#[test]
fn advice_explains_cue_bids_in_every_system() {
    use super::Hand;
    use crate::Bid::*;
    use bridge_deck::Suit::{Clubs, Diamonds, Hearts};

    let opener: Cards = "S A32 H AKQ432 D 43 C A2".parse().unwrap();
    let responder: Cards = "S KQJ H T987 D QJ5 C KJ3".parse().unwrap();
    let opening = [Suit(1, Hearts), Pass];
    let jacoby = [Suit(1, Hearts), Pass, NT(2), Pass];
    let cue = [Suit(1, Hearts), Pass, NT(2), Pass, Suit(3, Clubs), Pass];
    for system in super::BiddingSystem::ALL {
        let table = system.convention();
        assert_eq!(
            table.bid_for(&[], &Hand::from(opener)), Suit(1, Hearts), "{}", system.name()
        );
        if system != super::BiddingSystem::Sheets {
            // Opener rebids as the SAYC booklet says, and responder cues
            // after it.
            let short = "S A32 H AKQ43 D 5 C K432".parse().unwrap();
            let text = format_as!(UTF8, table.advice(&jacoby, short)).into_string();
            assert!(text.contains("Suggested: 3♦ Rebid after Jacoby 2NT"), "{}: {text}", system.name());
            assert!(text.contains("at most 1 diamond"), "{}: {text}", system.name());
            let rebid = [jacoby.as_slice(), &[Suit(3, Diamonds), Pass]].concat();
            let slammy = "S AQ H J7432 D AKJT C 65".parse().unwrap();
            let text = format_as!(UTF8, table.advice(&rebid, slammy)).into_string();
            assert!(text.contains("Suggested: 3♠ Cue bid"), "{}: {text}", system.name());
            continue;
        }
        assert_eq!(
            table.bid_for(&opening, &Hand::from(responder)), NT(2), "{}", system.name()
        );

        let text = format_as!(UTF8, table.advice(&jacoby, opener)).into_string();
        assert!(text.contains("Suggested: 3♣ Cue bid"), "{}: {text}", system.name());
        assert!(
            text.contains("and first-round control of clubs"), "{}: {text}", system.name()
        );

        let text = format_as!(UTF8, table.advice(&cue, responder)).into_string();
        assert!(
            text.contains("Suggested: 4♥ Sign-off after a cue bid"), "{}: {text}", system.name()
        );
        assert!(text.contains("first-round control of clubs"), "{}: {text}", system.name());

        let returning = "S KQJ H T987 D A54 C KQ3".parse().unwrap();
        let text = format_as!(UTF8, table.advice(&cue, returning)).into_string();
        assert!(text.contains("Suggested: 3♦ Return cue"), "{}: {text}", system.name());
        assert!(text.contains("It shows first-round control of diamonds"), "{}: {text}", system.name());

        let returned = [cue.as_slice(), &[Suit(3, Diamonds), Pass]].concat();
        let no_spades = "S K32 H AKQ432 D 43 C A2".parse().unwrap();
        let text = format_as!(UTF8, table.advice(&returned, no_spades)).into_string();
        assert!(text.contains("Suggested: 4♥ Sign-off after a cue bid"), "{}: {text}", system.name());
        assert!(text.contains("no first-round control of spades"), "{}: {text}", system.name());

        let strong = "S A54 H AKJ9 D AK5 C QJ3".parse().unwrap();
        let text = format_as!(UTF8, table.advice(&cue, strong)).into_string();
        assert!(text.contains("Suggested: 4NT") || text.contains("Suggested: 6♥"), "{}: {text}", system.name());
        assert!(text.contains("signing off in 4♥"), "{}: {text}", system.name());
    }
}

#[test]
fn advice_explains_a_minor_cue_and_signoff() {
    use crate::Bid::*;
    use bridge_deck::Suit::{Clubs, Diamonds, Hearts};

    let raise = [Suit(1, Clubs), Pass, Suit(2, Clubs), Pass];
    let return_cue = [raise.as_slice(), &[Suit(4, Diamonds), Pass, Suit(4, Hearts), Pass]].concat();
    for system in super::BiddingSystem::ALL {
        let table = system.convention();
        let opener = "S A32 H A32 C AKQJ432".parse().unwrap();
        let text = format_as!(UTF8, table.advice(&raise, opener)).into_string();
        assert!(text.contains("Suggested: 4♦ Cue bid"), "{}: {text}", system.name());

        let no_spades = "S K32 H K32 C AKQJ432".parse().unwrap();
        let text = format_as!(UTF8, table.advice(&return_cue, no_spades)).into_string();
        assert!(text.contains("Suggested: 5♣ Sign-off after a cue bid"), "{}: {text}", system.name());
        assert!(text.contains("no first-round control of spades"), "{}: {text}", system.name());
    }
}

#[test]
fn advice_on_a_rebid_after_one_notrump() {
    use crate::Bid::*;
    use bridge_deck::Suit::Hearts;
    // 2NT shows more than the opening did, so partner can bid 3NT.
    check(
        &[Suit(1, Hearts), Pass, NT(1), Pass],
        "S A2 H KQ976 D AJ3 C KQ2",
        expect![[r#"
            Partner bid 1NT, showing at most 3 spades and 6–9 high card points.
            You opened 1♥, showing 5+ hearts and 13–21 long high card points.
            Your hand: 19 HCP, 20 LHCP and 20 SHCP in hearts, with 2♠ 5♥ 3♦ 3♣.
            Together you have 25–28 high card points.
            You should bid, since 2NT does better than leaving partner's 1NT.
            Suggested: 2NT Rebid (Balanced, 18-19 high card points). It shows a balanced hand and 18–19 high card points. Your 19 high card points are near the top of that range.
            ♠ 2♠ New suit (Reverse): needs 4+ spades (you have 2).
            ♥ 2♥ Rebid (6+ card suit): needs 6+ hearts (you have 5) and 13–15 long high card points (you have 20).
            ♥ 3♥ Jump rebid (6+ card suit, invitational): needs 6+ hearts (you have 5) and 16–18 long high card points (you have 20).
            ♦ 2♦ New suit: needs 4+ diamonds (you have 3).
            ♣ 2♣ New suit: needs 4+ clubs (you have 3).
            NT 3NT also fits, but the system prefers 2NT.
            Pass: partner's 1NT would make about 96%."#]],
    );
}

#[test]
fn advice_in_competition() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    // With nine trumps and partner opening, the competitive judgement
    // competes over their overcall; dealing partner's hands, two, three and
    // four hearts are within an IMP of each other, and two gains the most.
    check(
        &[Suit(1, Hearts), Suit(1, Spades)],
        "S 32 H K432 D A432 C 432",
        expect![[r#"
            Partner opened 1♥, showing 5+ hearts and 13–21 long high card points.
            Your right-hand opponent bid 1♠, showing 5+ spades and 8–16 high card points.
            Your hand: 7 HCP, 7 LHCP and 8 SHCP in hearts, with 2♠ 4♥ 4♦ 3♣.
            Together you have 20–28 high card points and 9+ hearts.
            You should bid, since 2♥ does better than leaving their 1♠.
            Suggested: 2♥. Partner probably holds about 13 high card points. With your hand that counts 24½ for 2♥, whose threshold is 19: it makes about 95%, where their 1♠ would make about 90%. Counting as a player can at the table, partner as the middle of what partner has shown: your 8½ suit high card points in hearts, partner's about 14 high card points, +3 for partner's 5 hearts, 1 for each beyond two: 25½ against 20½ for 2♥, where it makes about 90%.
            ♥ 3♥ makes about 76%, better than passing.
            ♥ 4♥ makes about 41%, better than passing.
            Pass: their 1♠ would make about 90%."#]],
    );
}

#[test]
fn a_hand_that_is_not_balanced_misses_a_balanced_opening() {
    use std::str::FromStr;
    // Two doubletons are not balanced, though no suit is short or long.
    let advice =
        Convention::sayc().advice(&[], Cards::from_str("S AKJ32 H KQ32 D A2 C 32").unwrap());
    let text = format_as!(UTF8, advice).into_string();
    assert!(
        text.contains("1NT Opening 1NT: needs a balanced hand."),
        "{}",
        text
    );
}

#[test]
fn advice_html_is_well_formed() {
    // Every element the template opens is closed again.
    for system in super::BiddingSystem::ALL {
        let convention = system.convention();
        for (_, hands, bids) in super::seeded_deals(system.convention(), 20) {
            for i in 0..bids.len() {
                let html =
                    format_as!(HTML, convention.advice(&bids[..i], hands[i % 4])).into_string();
                for tag in ["details", "table", "tr", "th", "td", "p", "strong"] {
                    let opened = html.matches(&format!("<{} ", tag)).count()
                        + html.matches(&format!("<{}>", tag)).count();
                    let closed = html.matches(&format!("</{}>", tag)).count();
                    assert_eq!(
                        opened,
                        closed,
                        "<{}> after {}:\n{}",
                        tag,
                        super::bids_string(&bids[..i]),
                        html
                    );
                }
                assert_eq!(html.matches("id=\"advice\"").count(), 1);
            }
        }
    }
}

#[test]
fn advice_names_four_of_a_major_as_the_game() {
    use crate::Bid::*;
    use bridge_deck::Suit::Hearts;
    // With the points for game and a heart fit, the game is 4♥, not 5♥.
    check(
        &[Suit(1, Hearts), Pass],
        "S A32 H KQ54 D AQ3 C K32",
        expect![[r#"
            Partner opened 1♥, showing 5+ hearts and 13–21 long high card points.
            Your hand: 18 HCP, 18 LHCP and 18 SHCP in hearts, with 3♠ 4♥ 3♦ 3♣.
            Together you have 31+ high card points and 9+ hearts.
            You should bid, since a pass would show at most 5 high card points (you have 18).
            Suggested: 2NT Jacoby 2NT (4+ card support). It shows 4+ hearts and 13+ suit high card points in hearts. It commits you both to game.
            ♠ 1♠ Response (4+ spades): needs 4+ spades (you have 3).
            ♥ 3♥ Limit raise (3+ card support): needs 10–11 suit high card points in hearts (you have 18).
            ♥ 6♥ also fits, but the system prefers 2NT.
            ♦ 2♦ Two-level response (New suit): needs 4+ diamonds (you have 3).
            NT 3NT game: makes about 98%, better than passing.
            NT 3NT Response (Balanced, two card support): needs at most 2 hearts (you have 4) and 15–17 high card points (you have 18).
            NT 6NT makes about 49%, worse than 3NT.
            Other 2♣ Two-level response: also fits, but the system prefers 2NT."#]],
    );
}

/// The hand that made a call lies within the bounds of what the table says
/// the call means, for every kind of meaning but a pass of a simple or rule
/// meaning (which the robot makes when nothing else fits), on the auctions
/// that the robots bid; passes are counted apart, by the kind of their
/// meaning, since `shown` takes the bounds of passes too.  The
/// bounds of forced and contract bids are what `shown_bounds` trusts.
#[test]
fn hands_lie_within_the_bounds_of_their_calls() {
    use rayon::prelude::*;
    let mut counts = std::collections::BTreeMap::<String, (usize, usize)>::new();
    let games: Vec<(&std::sync::Arc<Convention>, Vec<Cards>, Vec<Bid>)> = super::BiddingSystem::ALL
        .into_iter()
        .flat_map(|system| super::seeded_deals(system.convention(), 200).into_iter().map(move |(_, hands, bids)| (system.table(), hands, bids)))
        .collect();
    // Each call's kind of meaning and whether its hand lies outside it,
    // found in parallel, since the competitive judgement takes a while.
    let calls: Vec<(String, bool)> = games
        .par_iter()
        .flat_map_iter(|(table, hands, bids)| {
            bids.iter().enumerate().filter_map(move |(i, &bid)| {
                let meaning = table.refine(&bids[..=i])?;
                let kind = match &meaning {
                    Convention::Simple { .. } | Convention::Rule { .. } => "simple or rule",
                    Convention::Either(_) => "either",
                    Convention::Forced { .. } => "forced",
                    Convention::Explored { .. } => "explored",
                    _ => "other",
                };
                let kind = if bid == Bid::Pass {
                    format!("pass, {kind}")
                } else {
                    kind.to_string()
                };
                let (min, max) = meaning.bounds();
                let values = hands[i % 4].values();
                Some((kind, !values.within(min, max)))
            })
        })
        .collect();
    for (kind, outside) in calls {
        let count = counts.entry(kind).or_default();
        count.0 += 1;
        count.1 += usize::from(outside);
    }
    for (kind, (calls, outside)) in counts {
        println!("{kind}: {outside} of {calls} calls were made with a hand outside the bounds");
        // A robot passes when nothing fits, so a few passes of a simple
        // or rule meaning lie outside it (a hole before `shown_bounds` read
        // natural bounds); no other pass or call does.
        assert!(kind == "pass, simple or rule" || outside == 0, "{kind}");
    }
}

#[test]
fn a_part_says_what_it_does_to_their_count() {
    // A part that counts against the opponents' contract says so, beside
    // what it adds to ours.
    let text = |part, ours, theirs| format_as!(UTF8, part_text(part, ours, theirs, None)).into_string();
    assert_eq!("your short suits (+2)", text(compete::Part::Short, 2.0, 0.0));
    assert_eq!("your side's stack of their trumps (their count −1)", text(compete::Part::Stack, 0.0, -1.0));
    assert_eq!("your unprotected honours (−½, their count +½)", text(compete::Part::Unprotected, -0.5, 0.5));
    // Against partner's contract, a part says what it adds to its count,
    // once when it adds the same as to the bid's.
    let partners = |part, ours, theirs| format_as!(UTF8, part_text(part, ours, theirs, Some(crate::Bid::Suit(2, bridge_deck::Suit::Hearts)))).into_string();
    assert_eq!("your short suits (+2)", partners(compete::Part::Short, 2.0, 2.0));
    assert_eq!("your short suits (+2, +1 for 2♥)", partners(compete::Part::Short, 2.0, 1.0));
}

#[test]
fn advice_on_a_judged_raise() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    // Partner's 3♥ over the opening was the judgement's, and with four
    // trumps and two aces the judgement raises it to game.
    check(
        &[Suit(1, Spades), Suit(3, Hearts), Pass],
        "S KJ852 H A732 D AT7 C Q",
        expect![[r#"
            Partner bid 3♥, showing 6+ hearts and 8–12 high card points.
            Your left-hand opponent opened 1♠, showing 5+ spades and 13–21 long high card points.
            Your hand: 14 HCP, 15 LHCP and 16 SHCP in hearts, with 5♠ 4♥ 3♦ 1♣.
            Together you have 22–26 high card points and 10+ hearts.
            You should bid, since 4♥ does better than leaving partner's 3♥.
            Suggested: 4♥. Partner probably holds about 9 high card points. Opposite the hands that partner bids that with, yours count about 28½ for 4♥: it makes about 84%, where partner's 3♥ would make about 99%. Counting as a player can at the table, partner as the middle of what partner has shown: your 16 suit high card points in hearts, partner's about 10 high card points, +4 for partner's 6 hearts, 1 for each beyond two: 30 against 25 for 4♥, where it makes about 88%.
            Pass: partner's 3♥ would make about 99%."#]],
    );
}

#[test]
fn advice_on_an_invitation_says_the_rule() {
    use crate::Bid::*;
    // Sheets leaves 1NT-2NT to the judgement, where raising invites.
    let text = advice_text(Convention::sheets(), &[NT(1), Pass, NT(2), Pass], "S AQ2 H KJ3 D KJ32 C Q32");
    assert!(text.contains("Suggested: 3NT"), "{text}");
    assert!(text.contains("Partner's raise invites game: bid it with 16+ high card points"), "{text}");
}

#[test]
fn advice_says_what_the_ask_is_worth() {
    // Sheets deal 304: North has agreed spades with South and asks.
    let bids: Vec<Bid> = "1C P 1S P 1N P 3N P 4S P".split_whitespace().map(|c| super::datagen::parse_call(c).unwrap()).collect();
    let text = advice_text(Convention::sheets(), &bids, "S A9532 H 3 D AK5 C A1054");
    assert!(text.contains("Suggested: 4NT"), "{text}");
    assert!(text.contains("4NT asks for key cards in spades (Key-card Blackwood 1430); placed after the answer, the contract makes about"), "{text}");
    assert!(text.contains("After each answer you would place the contract"), "{text}");
    assert!(!text.contains("for 4NT, whose threshold"), "{text}");
}

#[test]
fn advice_names_what_the_count_for_slams_takes_off() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    // A game, where a slam would be bid but for the suits that neither hand
    // controls (on average over partner's hands, since partner may hold the
    // aces).
    let game = advice_text(Convention::sayc(), &[Suit(1, Hearts), Suit(2, Spades)], "S 32 H AJT6 D AK C K9832");
    assert!(game.contains("Suggested: 4♥"), "{game}");
    assert!(game.contains("Without suits that neither of you controls (−1⅛) you would bid 6♥ instead."), "{game}");
    // A slam that short suits make, where without them the judgement would
    // rather defend their 2♠.
    let slam = advice_text(Convention::sayc(), &[Suit(1, Hearts), Suit(2, Spades)], "S KQJ2 H 2 D AKQJ87 C K3");
    assert!(slam.contains("Suggested: 6♦"), "{slam}");
    assert!(slam.contains("Without your short suits (+4½) you would pass instead."), "{slam}");
}

#[test]
fn advice_says_what_a_call_relies_on_partner_for() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    let text = |history: &[Bid], hand: &str| advice_text(Convention::sayc(), history, hand);
    // With no clubs opposite, there would be no slam.
    let slam = text(&[Suit(1, Hearts), Suit(2, Spades)], "S A H 95 D AJ86 C AKQJ94");
    assert!(slam.contains("Partner probably holds about 12 high card points and 2 clubs, though they haven't promised any clubs."), "{slam}");
    assert!(slam.contains("for 6♣, whose threshold is 32:"), "{slam}");
    // Neither points nor spades promised, and only without both would the
    // game be a clear loss.
    let game = text(&[Suit(3, Diamonds)], "S AKQJ32 H AJ D 8 C AQ74");
    assert!(game.contains("about 6 high card points and 3 spades, though they haven't promised any high card points or spades. If they held only that, you would pass instead."), "{game}");
}

#[test]
fn advice_on_a_judged_notrump() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    // With no fit, the judgement bids game in notrump over the overcall.
    check(
        &[Suit(1, Diamonds), Suit(1, Spades)],
        "S AK984 H J4 D 765 C KQ5",
        expect![[r#"
            Partner opened 1♦, showing at most 4 spades, at most 4 hearts, 3+ diamonds and 13–21 long high card points.
            Your right-hand opponent bid 1♠, showing 5+ spades and 8–16 high card points.
            Your hand: 13 HCP, 14 LHCP and 13 SHCP in diamonds, with 5♠ 2♥ 3♦ 3♣.
            Together you have 26–34 high card points.
            You should bid, since 3NT does better than leaving their 1♠.
            Suggested: 3NT. Partner probably holds about 13 high card points. With your hand that counts 26½ for 3NT, whose threshold is 24: it makes about 77%, where their 1♠ would make about 5%. Counting as a player can at the table, partner as the middle of what partner has shown: your 13 high card points, partner's about 13½ high card points: 26½ against 24½ for 3NT, where it makes about 73%.
            Pass: their 1♠ would make about 5%."#]],
    );
}

#[test]
fn advice_on_their_forcing_bid_and_on_passing_out() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    let hand = "S J974 H 63 D KJT C JT76";
    let suggested = |bids: &[Bid]| {
        let text = advice_text(Convention::sayc(), bids, hand);
        text.lines().find(|line| line.starts_with("Suggested:")).unwrap_or_default().to_string()
    };
    // Over their Michaels cue bid, which forces their partner, passing does
    // not leave them in 2♦.
    let michaels = [Pass, Suit(1, Diamonds), Suit(2, Diamonds)];
    assert_eq!(suggested(&michaels), "Suggested: Pass. Their 2♦ forces their partner to bid again.");
    // With nothing that fits, the pass that ends the auction is named.
    let out = [Pass, Suit(1, Diamonds), Suit(2, Diamonds), Pass, Suit(2, Spades), Pass, Pass];
    assert_eq!(suggested(&out), "Suggested: Pass. No bid fits your hand, and passing ends the auction in their 2♠.");
}

#[test]
fn advice_names_the_vulnerability_where_it_changes_the_call() {
    use crate::Bid::*;
    use crate::Vulnerable;
    use bridge_deck::Suit::*;
    // Over their 1♥, partner's 1♠ and their 4♥, the seat to call is on the
    // other side from the dealer.
    let bids = [Suit(1, Hearts), Suit(1, Spades), Suit(4, Hearts)];
    let advice = |vulnerable| advice_text((**super::BiddingSystem::Sayc.table_at(vulnerable)).clone(), &bids, "S K932 H 32 D Q8432 C 92");
    // Vulnerability is said only where it changes the call: at favourable
    // vulnerability the hand saves, where with nobody vulnerable it passes,
    // as it does at unfavourable.
    let favourable = advice(Vulnerable { dealers: true, others: false });
    assert!(favourable.contains("They are vulnerable and you are not: with nobody vulnerable, the robot would pass instead."), "{favourable}");
    assert!(favourable.contains("Suggested: 4♠"), "{favourable}");
    let unfavourable = advice(Vulnerable { dealers: false, others: true });
    assert!(unfavourable.contains("Suggested: Pass."), "{unfavourable}");
    assert!(!unfavourable.contains("vulnerable"), "{unfavourable}");
    let nobody = advice(Vulnerable::default());
    assert!(!nobody.contains("vulnerable"), "{nobody}");
}

#[test]
fn the_vulnerability_line_words_each_call() {
    use crate::Bid::*;
    let text = |robots, without| vulnerability_text(false, true, robots, without).map(|t| format_as!(UTF8, t).into_string());
    assert_eq!(text(None, Double).as_deref(), Some("They are vulnerable and you are not: with nobody vulnerable, the robot would double instead."));
    // Where the suggestion is not the robot's call, the robot's is named.
    assert_eq!(
        text(Some(Pass), Suit(4, bridge_deck::Suit::Hearts)).as_deref(),
        Some("They are vulnerable and you are not: the robot would pass here, where with nobody vulnerable it would bid 4♥.")
    );
    assert!(vulnerability_text(false, false, None, Pass).is_none());
}

#[test]
fn advice_on_a_penalty_double() {
    use crate::Bid::*;
    use bridge_deck::Suit::Spades;
    // Partner's 1NT and their jump to 4♠, with 13 points and four spades
    // opposite 15–17: the defence counts enough to set them, so the
    // judgement doubles, whether or not the 4♠ bidder's partner has passed.
    // Only the suggestion is checked, not what the deals make of the calls.
    for bids in [&[NT(1), Suit(4, Spades)][..], &[Pass, NT(1), Suit(4, Spades)]] {
        let text = advice_text(Convention::sayc(), bids, "S KJ94 H K32 D A32 C Q32");
        let suggested = text.lines().find(|line| line.starts_with("Suggested:")).unwrap_or_default();
        assert!(
            suggested.starts_with(
                "Suggested: X Penalty double. You count 29 defence points (13 SHCP in spades, at least 15 high card points from partner and 1 quick trick), against which, if partner has no more, their 4♠ would make about"
            ),
            "{text}"
        );
    }
}

#[test]
fn advice_on_bidding_over_their_game() {
    use crate::Bid::*;
    use bridge_deck::Suit::{Hearts, Spades};
    let auction = [Suit(1, Hearts), Suit(1, Spades), Suit(4, Hearts)];
    // With partner strong 4♠ makes, and with partner weak it goes down but
    // their 4♥ would have made: the advice tells both.
    check(&auction, "S KJ864 H 2 D K9743 C 93", expect![[r#"
        Partner bid 1♠, showing 5+ spades and 8–16 high card points.
        Your right-hand opponent bid 4♥, showing 3+ hearts and 9–14 high card points.
        Your left-hand opponent opened 1♥, showing 5+ hearts and 13–21 long high card points.
        Your hand: 7 HCP, 9 LHCP and 11 SHCP in spades, with 5♠ 1♥ 5♦ 2♣.
        Together you have 15–23 high card points and 10+ spades.
        You should bid, since 4♠ does better than leaving their 4♥.
        Suggested: 4♠. Partner probably holds about 10 high card points. With your hand that counts 24 for 4♠, whose threshold is 25: it makes about 39%, where their 4♥ would make about 78%. If partner has about 12 high card points, your 4♠ should make, and so would their 4♥: better than passing. If partner has about 9, your 4♠ would likely go down one, but their 4♥ would make: still better than passing. Over their game a bid has to be good either way, and counts the lesser. Without your short suits (+4½) or partner's trumps beyond three (+2¼) you would pass instead. Counting as a player can at the table, partner as the middle of what partner has shown: your 11½ suit high card points in spades, partner's about 9½ high card points, +3 for partner's 5 spades, 1 for each beyond two: 24 against 25 for 4♠, where it makes about 39%.
        Pass: their 4♥ would make about 78%."#]]);
    // With Q8642, 4♠ most likely goes down and their 4♥ makes
    // whatever partner holds, so the advice gives only the lesser gain.
    check(&auction, "S Q8642 H 2 D K9743 C 93", expect![[r#"
        Partner bid 1♠, showing 5+ spades and 8–16 high card points.
        Your right-hand opponent bid 4♥, showing 3+ hearts and 9–14 high card points.
        Your left-hand opponent opened 1♥, showing 5+ hearts and 13–21 long high card points.
        Your hand: 5 HCP, 7 LHCP and 9 SHCP in spades, with 5♠ 1♥ 5♦ 2♣.
        Together you have 13–21 high card points and 10+ spades.
        You should bid, since 4♠ does better than leaving their 4♥.
        Suggested: 4♠. Partner probably holds about 11 high card points. With your hand that counts 23 for 4♠, whose threshold is 25: it makes about 30%, where their 4♥ would make about 82%. Without your short suits (+4½) or partner's trumps beyond three (+2¼) you would pass instead. Counting as a player can at the table, partner as the middle of what partner has shown: your 9½ suit high card points in spades, partner's about 10 high card points, +3 for partner's 5 spades, 1 for each beyond two: 22½ against 25 for 4♠, where it makes about 26%.
        Pass: their 4♥ would make about 82%."#]]);
}

#[test]
fn bounds_on_controls_and_key_cards_have_words() {
    use bridge_deck::Suit::{Hearts, Spades};
    let said = |min: HandValuation, max: HandValuation| format_as!(UTF8, phrases(describe(&min, &max))).into_string();
    let mut cue = HandValuation::MIN;
    cue.first_round_control[Spades] = 1;
    assert_eq!("first-round control of spades", said(cue, HandValuation::MAX));
    let mut second = HandValuation::MIN;
    second.second_round_control[Hearts] = 1;
    assert_eq!("second-round control of hearts", said(second, HandValuation::MAX));
    let mut ace = HandValuation::MIN;
    ace.ace_in_suit[Hearts] = 1;
    assert_eq!("the ace of hearts", said(ace, HandValuation::MAX));
    let mut no_king = HandValuation::MAX;
    no_king.king_in_suit[Spades] = 0;
    assert_eq!("no king of spades", said(HandValuation::MIN, no_king));
    let mut keys = HandValuation::MIN;
    keys.keycards[Spades] = 2;
    assert_eq!("2+ key cards with spades as trumps", said(keys, HandValuation::MAX));
    // A hand that has no ace is not told that it has 0 of one.
    let (misses, _) = misses(&ace, &HandValuation::MAX, &"S AKQ H 5432 D 5432 C 432".parse::<Cards>().unwrap().values());
    assert_eq!(1, misses.len());
    assert_eq!("the ace of hearts", format_as!(UTF8, misses.into_iter().next().unwrap().text()).into_string());
}

#[test]
fn advice_names_an_invitation_and_what_it_asks() {
    use crate::Bid::*;
    // Sheets leaves 1NT-2NT to the judgement.  The one who invites is told
    // that the bid invites, and the one who is invited, what to answer by.
    let table = Convention::sheets();
    let inviting = advice_text(table.clone(), &[NT(1), Pass], "S AK2 H K432 D QJ4 C K54");
    assert!(inviting.contains("2NT invites 3NT, which partner bids with 16+ high card points"), "{inviting}");
    let invited = advice_text(table.clone(), &[NT(1), Pass, NT(2), Pass], "S AQ2 H KJ3 D KJ32 C Q32");
    assert!(invited.contains("Partner bid 2NT to invite 3NT."), "{invited}");
    assert!(invited.contains("bid it with 16+ high card points"), "{invited}");
    // The hover over the bid says the same, with no name of a convention.
    let hover = table.refine(&[NT(1), Pass, NT(2)]).unwrap().description().into_string();
    assert!(hover.contains("Invites 3NT"), "{hover}");
    assert!(hover.contains("count of at least 16 (high card points)"), "{hover}");
    assert!(!hover.contains("Judgement"), "{hover}");
}

#[test]
fn advice_says_when_a_hand_does_not_fit_what_it_has_shown() {
    use crate::Bid::*;
    use bridge_deck::Suit::*;
    // The 2♥ showed at most 11 points, and this hand has 13.  The robot would
    // not bid 4♥ with it, but it is the best bid, and a person is told so.
    let bids = [Suit(1, Hearts), Suit(1, Spades), Suit(2, Hearts), Pass, Suit(3, Hearts), Pass];
    let text = advice_text(Convention::sheets(), &bids, "S 32 H AQ432 D A43 C K43");
    assert!(text.contains("Your hand does not fit what you have shown, which needs at most 11 high card points (you have 13)."), "{text}");
    assert!(text.contains("Suggested: 4♥."), "{text}");
    assert!(text.contains("The robot would not bid it"), "{text}");
    // With a hand that fits, the suggestion is the robot's, with no remark.
    let text = advice_text(Convention::sheets(), &bids, "S 32 H AQ432 D A43 C 432");
    assert!(text.contains("Suggested: 4♥."), "{text}");
    assert!(!text.contains("does not fit"), "{text}");
    assert!(!text.contains("The robot would not bid it"), "{text}");
}

#[test]
fn advice_does_not_splinter_with_three_spades() {
    use crate::Bid::*;
    use bridge_deck::Suit::Diamonds;
    // Three spades and no singleton: 3♠ is no splinter, and the system raises.
    check(
        &[Pass, Pass, Suit(1, Diamonds), Pass],
        "S 964 H Q93 D KQJ5 C K86",
        expect![[r#"
            Partner opened 1♦, showing at most 4 spades, at most 4 hearts, 3+ diamonds and 13–21 long high card points.
            Your hand: 11 HCP, 11 LHCP and 11 SHCP in diamonds, with 3♠ 3♥ 4♦ 3♣.
            Together you have 24–32 high card points.
            You should bid, since a pass would show at most 5 high card points (you have 11).
            Suggested: 3♦ Limit raise (4+ card support). It shows 4+ diamonds and 10–12 suit high card points in diamonds.
            ♥ 1♥ Response (4+ hearts): needs 4+ hearts (you have 3).
            ♦ 2♦ Single raise (4+ card support): needs 6–9 suit high card points in diamonds (you have 11).
            NT 3NT game: makes about 65%, better than passing. After 3♦, partner bids it with 14+ high card points.
            NT 1NT Response (No fit and no suit to bid): needs 6–10 high card points (you have 11).
            NT 2NT Response (Balanced, no 4 card major): needs 13–15 high card points (you have 11).
            Other 2♣ Two-level response: also fits, but the system prefers 3♦."#]],
    );
}
