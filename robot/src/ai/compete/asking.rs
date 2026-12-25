//! The judgement's asks: for aces or key cards before a slam, and for a
//! feature over partner's weak two.  The schemes that partner answers by,
//! the answers, and the suit that an ask counts key cards in.
//!
//! Each ask is a convention that the judgement owns ([`Asking`]).
//!
//! An ask for aces is 4NT, or where the table plays it, Gerber's 4C over
//! partner's natural 1NT or 2NT ([`options`]).  Its answers are the four
//! calls above it, each a step that shows a count of the scheme's cards (and
//! for key cards, in two steps, whether partner holds the queen of trumps).
//! A step shows more than one count, which the asker's own cards tell apart:
//! a hand that holds an ace knows partner cannot hold all four.
//!
//! The ask for a feature is 2NT directly over partner's weak two, where the
//! table plays it, as the SAYC booklet has it: opener rebids the suit with a
//! minimum, and with a maximum bids another suit in which it holds the ace
//! or king, or with none, 3NT.

use super::super::{cue, earlier_auctions, Convention, Explanation, Fit, Forcing};
use super::super::datagen::game_in;
use super::{Judgeable, Scored};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use wording::{and, or, Text};

/// How partner answers an ask for aces or key cards.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Scheme {
    /// Plain Blackwood: the four aces, in steps of none or four, one, two
    /// and three.
    Aces,
    /// Roman key-card Blackwood, 1430: the four aces and the king of
    /// trumps, in steps of one or four, none or three, and two without the
    /// queen of trumps or with it.
    KeyCards1430,
    /// Roman key-card Blackwood, 0314: as 1430, with the first two steps
    /// the other way round.
    KeyCards0314,
}

/// What an ask asks partner for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Asked {
    /// A count of aces or key cards, answered by the scheme.
    Cards(Scheme),
    /// A feature over a weak two: with a minimum ([`MINIMUM_WEAK_TWO`]),
    /// three of the suit; with a maximum, three of the cheapest other suit
    /// in which the hand holds the ace or king, or with none, 3NT.
    Feature,
}

/// The most high card points of a minimum weak two, which the SAYC booklet
/// gives as 5–8.
pub(crate) const MINIMUM_WEAK_TWO: u8 = 8;

/// The answers to the ask for a feature, by step: three of each suit, from
/// clubs up, and 3NT.
const FEATURE_ANSWERS: [Bid; 5] = [
    Bid::Suit(3, Suit::Clubs),
    Bid::Suit(3, Suit::Diamonds),
    Bid::Suit(3, Suit::Hearts),
    Bid::Suit(3, Suit::Spades),
    Bid::NT(3),
];

/// Whether `hand` holds the ace or king of `suit`.
fn feature(hand: &HandValuation, suit: Suit) -> bool {
    hand.ace_in_suit[suit] + hand.king_in_suit[suit] > 0
}

/// The step with which `hand` answers the ask for a feature over a weak
/// two in `suit`: the suit's own with a minimum, otherwise the cheapest
/// other suit's with its ace or king, or 3NT's.
fn feature_step(hand: &HandValuation, suit: Suit) -> usize {
    if hand.hcp <= MINIMUM_WEAK_TWO {
        return suit as usize;
    }
    Suit::ALL.into_iter().find(|&s| s != suit && feature(hand, s)).map_or(4, |s| s as usize)
}

/// What answering the ask for a feature over a weak two in `suit` with
/// `step` shows, in words.
fn describe_feature(step: usize, suit: Suit) -> String {
    match FEATURE_ANSWERS[step] {
        Bid::Suit(_, s) if s == suit => format!("Answers partner's ask for a feature: a minimum, at most {MINIMUM_WEAK_TWO} high card points."),
        Bid::Suit(_, s) => format!("Answers partner's ask for a feature: a maximum, with the ace or king of {}.", s.name()),
        _ => format!("Answers partner's ask for a feature: a maximum, with no ace or king outside {}.", suit.name()),
    }
}

impl Scheme {
    /// How many cards the scheme counts: the four aces, or with the king of
    /// trumps five key cards.
    pub(crate) fn cards(self) -> u8 {
        match self {
            Scheme::Aces => 4,
            Scheme::KeyCards1430 | Scheme::KeyCards0314 => 5,
        }
    }

    /// The scheme's cards in `hand`, with `trumps` as trumps.  Key cards
    /// are counted only in an agreed suit ([`ask_after`]).
    pub(crate) fn held(self, hand: &HandValuation, trumps: Option<Suit>) -> u8 {
        match self {
            Scheme::Aces => hand.aces,
            Scheme::KeyCards1430 | Scheme::KeyCards0314 => hand.keycards[key_suit(trumps)],
        }
    }

    /// The step, from 0 to 3, with which `hand` answers, with `trumps` as
    /// trumps.  Key cards go by their count less threes: the steps for one
    /// or four and none or three, and for two (or all five) a step without
    /// the queen of trumps and one with it.
    pub(crate) fn step(self, hand: &HandValuation, trumps: Option<Suit>) -> usize {
        let held = self.held(hand, trumps);
        match (self, held % 3) {
            (Scheme::Aces, _) => usize::from(held % 4),
            (Scheme::KeyCards1430, 1) | (Scheme::KeyCards0314, 0) => 0,
            (Scheme::KeyCards1430, 0) | (Scheme::KeyCards0314, 1) => 1,
            _ => 2 + usize::from(hand.queen_in_suit[key_suit(trumps)] > 0),
        }
    }

    /// The name of the ask in this scheme.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Scheme::Aces => "Blackwood",
            Scheme::KeyCards1430 => "Key-card Blackwood 1430",
            Scheme::KeyCards0314 => "Key-card Blackwood 0314",
        }
    }

    /// What answering with `step` shows, in words, with `trumps` agreed.
    pub(crate) fn describe(self, step: usize, trumps: Option<Suit>) -> String {
        let counts: Vec<String> = self.shown(step).iter().filter(|&&(n, _)| n <= self.cards()).map(|(n, _)| n.to_string()).collect();
        let what = match self {
            Scheme::Aces => "aces".to_string(),
            _ => format!("key cards (the aces and the king of {})", key_suit(trumps).name()),
        };
        let queen = match self.shown(step)[0].1 {
            Some(true) => format!(", with the queen of {}", key_suit(trumps).name()),
            Some(false) => format!(", without the queen of {}", key_suit(trumps).name()),
            None => String::new(),
        };
        format!("Answers partner's ask: {} {what}{queen}.", counts.join(" or "))
    }

    /// What `step` shows: each count of the scheme's cards that it may
    /// mean, with whether partner holds the queen of trumps, where it says.
    pub(crate) fn shown(self, step: usize) -> Vec<(u8, Option<bool>)> {
        let counts = |of: &[u8], queen: Option<bool>| of.iter().map(|&n| (n, queen)).collect();
        match (self, step) {
            (Scheme::Aces, 0) => counts(&[0, 4], None),
            (Scheme::Aces, n) => counts(&[n as u8], None),
            (Scheme::KeyCards1430, 0) | (Scheme::KeyCards0314, 1) => counts(&[1, 4], None),
            (Scheme::KeyCards1430, 1) | (Scheme::KeyCards0314, 0) => counts(&[0, 3], None),
            (_, n) => counts(&[2, 5], Some(n == 3)),
        }
    }

    /// The hands that answer with `step`, with `trumps` as trumps, as fits
    /// for a table's entry: one for each count that it may mean.
    pub(crate) fn fits(self, step: usize, trumps: Option<Suit>) -> Vec<Fit> {
        self.shown(step)
            .into_iter()
            .filter(|&(n, _)| n <= self.cards())
            .map(|(n, queen)| {
                let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
                match self {
                    Scheme::Aces => (min.aces, max.aces) = (n, n),
                    Scheme::KeyCards1430 | Scheme::KeyCards0314 => {
                        let trumps = key_suit(trumps);
                        (min.keycards[trumps], max.keycards[trumps]) = (n, n);
                    }
                }
                if let Some(queen) = queen {
                    let trumps = key_suit(trumps);
                    (min.queen_in_suit[trumps], max.queen_in_suit[trumps]) = (u8::from(queen), u8::from(queen));
                }
                Fit::new(min, max)
            })
            .collect()
    }
}

/// The hands that answer the ask for a feature over a weak two in `suit`
/// with `step`, as fits for a table's entry.
fn feature_fits(step: usize, suit: Suit) -> Vec<Fit> {
    let maximum = HandValuation::MIN.with_hcp(MINIMUM_WEAK_TWO + 1);
    // No ace or king in the other suits below `below`.
    let none_below = |below: Option<Suit>| {
        let mut max = HandValuation::MAX;
        for s in Suit::ALL.into_iter().filter(|&s| s != suit && below.is_none_or(|b| s < b)) {
            (max.ace_in_suit[s], max.king_in_suit[s]) = (0, 0);
        }
        max
    };
    match FEATURE_ANSWERS[step] {
        Bid::Suit(_, s) if s == suit => vec![Fit::new(HandValuation::MIN, HandValuation::MAX.with_hcp(MINIMUM_WEAK_TWO))],
        Bid::Suit(_, s) => {
            let max = none_below(Some(s));
            let (mut ace, mut king) = (maximum, maximum);
            ace.ace_in_suit[s] = 1;
            king.king_in_suit[s] = 1;
            vec![Fit::new(ace, max), Fit::new(king, max)]
        }
        _ => vec![Fit::new(maximum, none_below(None))],
    }
}

/// The suit that key cards are counted in: an ask for them is made only
/// with a suit agreed ([`ask_after`]).
fn key_suit(trumps: Option<Suit>) -> Suit {
    trumps.expect("key cards are counted only in an agreed suit")
}

/// The asks that the judgement makes.  Each is one of its conventions
/// ([`Scored::Ask`]), whose auctions say where it may be made, but for what
/// the notation of auctions cannot say: how the suit that it takes for
/// trumps is found ([`Asking::ask`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Asking {
    /// 4NT in a cue auction ([`cue::active`]), in its trumps.
    Cued(Scheme),
    /// 2NT directly over partner's weak two, for a feature.
    Feature,
    /// Gerber's 4C over partner's notrump that shows a balanced hand, for
    /// aces: in the suit that our side has agreed, if any.
    Gerber,
    /// 4NT in the suit that our side has agreed ([`agreed_suit`]).
    Agreed(Scheme),
    /// 4NT with none agreed, when neither partner has bid notrump (after
    /// which it is natural), and only with a known fit
    /// (`Situation::knows_a_fit`): in no suit for aces, and for key cards in
    /// partner's last suit, if partner's last call was one.
    Unagreed(Scheme),
}

impl Asking {
    /// The bid that asks.
    fn bid(self) -> Bid {
        match self {
            Asking::Feature => FEATURE,
            Asking::Gerber => GERBER,
            Asking::Cued(_) | Asking::Agreed(_) | Asking::Unagreed(_) => ASK,
        }
    }

    /// What it asks for.
    fn asked(self) -> Asked {
        match self {
            Asking::Feature => Asked::Feature,
            Asking::Gerber => Asked::Cards(Scheme::Aces),
            Asking::Cued(scheme) | Asking::Agreed(scheme) | Asking::Unagreed(scheme) => Asked::Cards(scheme),
        }
    }

    /// Its name.
    fn name(self) -> &'static str {
        match (self, self.asked()) {
            (Asking::Gerber, _) => "Gerber",
            (_, Asked::Cards(scheme)) => scheme.name(),
            (_, Asked::Feature) => "Feature ask",
        }
    }

    /// This ask after `history`, which its convention's auctions match, if
    /// it is made there.
    fn ask(self, table: &Convention, history: &[Bid]) -> Option<Ask> {
        let partners = history.split_last().map_or(&[][..], |(_, before)| before);
        let partners_suit = || match partners.last() {
            Some(&Bid::Suit(_, suit)) => Some(suit),
            _ => None,
        };
        let trumps = match self {
            Asking::Cued(_) => Some(cue::active(table, history)?.trumps),
            Asking::Feature => partners_suit().filter(|_| table.refine(partners).is_some_and(|m| m.is_preempt())),
            Asking::Gerber => {
                let balanced = table.refine(partners)?.bounds().0.length.iter().all(|&l| l >= 2);
                return balanced.then(|| Ask { asking: self, trumps: agreed_suit(history) });
            }
            Asking::Agreed(_) => agreed_suit(history),
            Asking::Unagreed(scheme) => {
                let ours = earlier_auctions(history, 1).chain(earlier_auctions(history, 3));
                if ours.into_iter().any(|calls| matches!(calls.last(), Some(Bid::NT(_)))) {
                    return None;
                }
                if scheme == Scheme::Aces {
                    return Some(Ask { asking: self, trumps: None });
                }
                partners_suit()
            }
        };
        trumps.map(|suit| Ask { asking: self, trumps: Some(suit) })
    }

    /// What it asks for, with the answers where they are always the same.
    fn description(self) -> Text {
        match self.asked() {
            Asked::Cards(scheme) => Text::from(format!("Asks for {}:", scheme_cards(scheme))) + self.steps(scheme),
            Asked::Feature => Text::from("Asks for an ace or king outside the suit opened"),
        }
    }

    /// Partner's answers by `scheme`, each with what it shows.
    fn steps(self, scheme: Scheme) -> Text {
        let ask = Ask { asking: self, trumps: None };
        and(ask.answers().enumerate().map(|(step, answer)| {
            let shown = scheme.shown(step);
            let counts = or(shown.iter().filter(|&&(n, _)| n <= scheme.cards()).map(|(n, _)| n.to_string()));
            let queen = match shown[0].1 {
                Some(true) => "with the queen of trumps",
                Some(false) => "without the queen of trumps",
                None => "",
            };
            Text::from(answer) + counts + queen
        }))
    }

    /// This ask as a convention of the judgement's, in `auctions`, with a
    /// hand of at least `min`.
    pub(crate) fn option(self, auctions: impl IntoIterator<Item = impl AsRef<str>>, min: HandValuation) -> Judgeable {
        (Scored::Ask(self), Convention::judgeable(self.name(), self.description(), auctions, min, Forcing::Forcing))
    }
}

/// An ask that the judgement may make ([`ask_after`]), and the suit that it
/// takes for trumps, if any (over a weak two, its suit).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Ask {
    pub(crate) asking: Asking,
    pub(crate) trumps: Option<Suit>,
}

impl Ask {
    /// The bid that asks.
    pub(crate) fn bid(self) -> Bid {
        self.asking.bid()
    }

    /// Whether the judgement asks only when it knows of a fit
    /// (`Situation::knows_a_fit`), as with 4NT and no suit agreed.
    pub(crate) fn needs_a_fit(self) -> bool {
        matches!(self.asking, Asking::Unagreed(_))
    }

    /// Whether this is Gerber's 4C.
    pub(crate) fn is_gerber(self) -> bool {
        self.asking == Asking::Gerber
    }

    /// How many answers the ask has: four for aces or key cards, and five
    /// for a feature.
    pub(crate) fn steps(self) -> usize {
        match self.asking.asked() {
            Asked::Cards(_) => 4,
            Asked::Feature => FEATURE_ANSWERS.len(),
        }
    }

    /// The answer `step`: for aces or key cards, a call above the ask, and
    /// for a feature, [`FEATURE_ANSWERS`].
    pub(crate) fn answer(self, step: usize) -> Bid {
        match self.asking.asked() {
            Asked::Cards(_) => Bid::from_index(self.bid().index() + 1 + step),
            Asked::Feature => FEATURE_ANSWERS[step],
        }
    }

    /// The answers to the ask, by step.
    pub(crate) fn answers(self) -> impl Iterator<Item = Bid> {
        (0..self.steps()).map(move |step| self.answer(step))
    }

    /// The step of `call` among the answers, if it is one.
    pub(crate) fn step_of(self, call: Bid) -> Option<usize> {
        self.answers().position(|a| a == call)
    }

    /// Whether this is the ask for a feature over a weak two.
    pub(crate) fn is_feature(self) -> bool {
        self.asking == Asking::Feature
    }

    /// Whether the ask counts key cards, in the suit taken for trumps.
    pub(crate) fn counts_key_cards(self) -> bool {
        matches!(self.asking.asked(), Asked::Cards(Scheme::KeyCards1430 | Scheme::KeyCards0314))
    }

    /// The suit taken for trumps, which an ask for key cards or a feature
    /// always has.
    fn suit(self) -> Suit {
        self.trumps.expect("key cards and a feature are asked for only with a suit")
    }

    /// The step with which `hand` answers.
    pub(crate) fn step(self, hand: &HandValuation) -> usize {
        match self.asking.asked() {
            Asked::Cards(scheme) => scheme.step(hand, self.trumps),
            Asked::Feature => feature_step(hand, self.suit()),
        }
    }

    /// The name of the ask.
    pub(crate) fn name(self) -> &'static str {
        self.asking.name()
    }

    /// The contracts that the asker may place after an answer, below the
    /// slams: 4NT after Gerber, and otherwise five of the agreed suit, or
    /// with none agreed, of any suit.  Then the slams in those suits and in
    /// notrump.  With no suit agreed, the asker places a suit contract only
    /// where its own hand is long enough to bid it
    /// ([`super::Situation::weigh_continuations`]).
    fn placements(self) -> Vec<Bid> {
        if self.is_feature() {
            // Three of the suit, 3NT, the game in the suit, and the slams.
            let suit = self.suit();
            return vec![Bid::Suit(3, suit), Bid::NT(3), game_in(Some(suit)), Bid::Suit(6, suit), Bid::NT(6)];
        }
        let suits: Vec<Suit> = self.trumps.map_or(Suit::ALL.to_vec(), |trumps| vec![trumps]);
        let below = if self.is_gerber() { vec![Bid::NT(4)] } else { suits.iter().map(|&suit| Bid::Suit(5, suit)).collect() };
        let slams = [6, 7].into_iter().flat_map(|level| suits.iter().map(move |&suit| Bid::Suit(level, suit)).chain([Bid::NT(level)]));
        below.into_iter().chain(slams).collect()
    }

    /// Whether the asker may place the contract in `call` after partner's
    /// answer `step` ([`Ask::placements`]): one that is not below the answer,
    /// and when it is the answer, by passing.
    pub(crate) fn continues(self, step: usize, call: Bid) -> bool {
        self.continuations(step).contains(&call)
    }

    /// The contracts that the asker may place after partner's answer `step`.
    pub(crate) fn continuations(self, step: usize) -> Vec<Bid> {
        let answer = self.answer(step);
        self.placements().into_iter().filter(|&call| call >= answer).collect()
    }

    /// What a page of the booklet says of answering with `step`: its name,
    /// what more there is to say, and the hands that do.  `None` where the
    /// ask itself says its answers ([`Asking::description`]).  A feature is
    /// said in words, since as fits ([`Ask::fits`]) it denies each ace and
    /// king of the cheaper suits.
    pub(crate) fn in_booklet(self, step: usize) -> Option<(&'static str, &'static str, Vec<Fit>)> {
        if !self.is_feature() {
            return None;
        }
        let maximum = || vec![Fit::new(HandValuation::MIN.with_hcp(MINIMUM_WEAK_TWO + 1), HandValuation::MAX)];
        Some(match self.answer(step) {
            Bid::Suit(_, suit) if suit == self.suit() => ("Minimum", "", self.fits(step)),
            Bid::Suit(..) => ("Feature", "The ace or king of the suit bid, the cheapest such suit", maximum()),
            _ => ("No feature", "No ace or king outside the suit opened", maximum()),
        })
    }

    /// What answering with `step` shows, in words.
    pub(crate) fn describe(self, step: usize) -> String {
        match self.asking.asked() {
            Asked::Cards(scheme) => scheme.describe(step, self.trumps),
            Asked::Feature => describe_feature(step, self.suit()),
        }
    }

    /// The hands that answer with `step`, as fits for a table's entry.
    pub(crate) fn fits(self, step: usize) -> Vec<Fit> {
        match self.asking.asked() {
            Asked::Cards(scheme) => scheme.fits(step, self.trumps),
            Asked::Feature => feature_fits(step, self.suit()),
        }
    }
}

/// The ask that the judgement of `table` may make after `history`, if any:
/// the first of its conventions that ask ([`options`], and [`cue::asks`]) to
/// be made there.
pub(crate) fn ask_after(table: &Convention, history: &[Bid]) -> Option<Ask> {
    let mut bids = history.to_vec();
    bids.push(Bid::Pass);
    table.judged_options().find_map(|(scored, entry)| {
        let &Scored::Ask(asking) = scored else { return None };
        *bids.last_mut().unwrap() = asking.bid();
        let ask = if entry.matches(&bids) { asking.ask(table, history) } else { None };
        debug_assert!(ask.is_none() || may_ask(&bids), "may_ask does not know of {ask:?}");
        ask
    })
}

/// The judgement's asks in no cue auction, in the order that they are looked
/// for ([`ask_after`]): if `feature`, the ask for one, as the SAYC booklet
/// has it; and if the table asks by `scheme`, if `gerber`, Gerber's directly
/// over partner's 1NT or 2NT, and 4NT, with a suit agreed or without.
pub(crate) fn options(scheme: Option<Scheme>, gerber: bool, feature: bool) -> Vec<Judgeable> {
    let any = HandValuation::MIN;
    let mut options = Vec::new();
    if feature {
        options.push(Asking::Feature.option(["^(P )?(P )?2[DHS] [PX] 2N$"], any));
    }
    if let Some(scheme) = scheme {
        if gerber {
            options.push(Asking::Gerber.option(["[12]N P 4C$"], any));
        }
        options.extend([Asking::Agreed(scheme), Asking::Unagreed(scheme)].map(|asking| asking.option(["4N$"], any)));
    }
    options
}

/// What a table says of the ask for a feature over a weak two.
pub(crate) fn feature_explanation() -> Explanation {
    Explanation::new(
        "Asking for a feature over a weak two",
        [format!(
            "Directly over partner's weak two, 2NT asks for a feature, and forces. Partner rebids \
             the suit with a minimum, at most {MINIMUM_WEAK_TWO} high card points. With more, \
             partner bids the cheapest other suit in which they hold the ace or king, or with none, \
             3NT. The asker then places the contract, against the hands it dealt partner that give \
             that answer: in three of partner's suit if that is no lower than the answer, in 3NT, \
             in game in the suit, or in a slam, whichever gains most. Partner passes it. It is the \
             judgement's: the hand asks when it expects asking, and then placing the contract, to \
             gain more IMPs than any other call it weighs, against the hands that it deals partner. \
             A raise of the weak two is to play."
        )],
    )
}

/// What a table whose judgement asks by `scheme`, and if `gerber` by
/// Gerber over partner's notrump, says of the ask, its answers and the
/// placement after them, worded from the scheme itself.
pub(crate) fn explanation(scheme: Scheme, gerber: bool) -> Explanation {
    let what = match scheme {
        Scheme::Aces => "aces",
        Scheme::KeyCards1430 | Scheme::KeyCards0314 => "key cards, the four aces and the king of the agreed suit,",
    };
    let unagreed = match scheme {
        Scheme::Aces => " With no suit agreed, 4NT asks for aces all the same, unless either of you has bid notrump, when it is natural.",
        Scheme::KeyCards1430 | Scheme::KeyCards0314 => " With no suit agreed, unless either of you has bid notrump, when it is natural, 4NT asks for key cards in partner's last suit.",
    };
    let mut paragraphs = vec![Text::from(format!(
        "When your side has agreed a suit by both bidding it, or by Jacoby 2NT followed by a cue bid, \
         4NT asks partner how many {what} \
         they hold, by {}.{unagreed} It is the judgement's: the hand asks when it expects asking, and \
         then placing the contract, to gain more IMPs than any other call it weighs, against the \
         hands that it deals partner. It does not ask in response to partner's judged bid.",
        scheme.name(),
    ))];
    if gerber {
        paragraphs.push(
            Text::from("Directly over partner's 1NT or 2NT that shows a balanced hand,")
                + GERBER
                + "asks for aces instead, by Gerber, and 4NT is natural. Partner answers"
                + Asking::Gerber.steps(Scheme::Aces)
                + ".",
        );
    }
    paragraphs.push(
        Text::from("Partner answers 4NT in steps:")
            + Asking::Agreed(scheme).steps(scheme)
            + format!(". Where a step may mean either of two counts, the asker's own {} tell which.", scheme_cards(scheme)),
    );
    let unagreed = match scheme {
        Scheme::Aces => "of a suit that the asker could bid",
        Scheme::KeyCards1430 | Scheme::KeyCards0314 => "of partner's suit",
    };
    let after_gerber = if gerber { ", or after Gerber in 4NT," } else { "" };
    paragraphs.push(Text::from(format!(
        "The asker then places the contract against the hands it dealt partner that give that \
         answer: in five of the agreed suit (with none agreed, {unagreed}){after_gerber} if the \
         answer is no higher (passing an answer that is that bid), or in six or seven of the \
         suit or of notrump, whichever gains most. Partner passes it. A double of the ask or of \
         the answer changes nothing: partner still answers, and the asker still places the \
         contract."
    )));
    Explanation::new("Asking for aces or key cards", paragraphs)
}

/// What the ask of `scheme` counts, in words.
pub(crate) fn scheme_cards(scheme: Scheme) -> &'static str {
    match scheme {
        Scheme::Aces => "aces",
        Scheme::KeyCards1430 | Scheme::KeyCards0314 => "key cards",
    }
}

/// Blackwood's ask for aces or key cards.
pub(crate) const ASK: Bid = Bid::NT(4);

/// Gerber's ask for aces over partner's notrump.
pub(crate) const GERBER: Bid = Bid::Suit(4, Suit::Clubs);

/// The ask for a feature over partner's weak two.
pub(crate) const FEATURE: Bid = Bid::NT(2);

/// Whether the last of `bids` may be an ask ([`ask_after`]), as a cheap
/// test of the calls before asking the table: 4NT anywhere, Gerber's 4C
/// only directly over 1NT or 2NT and a pass, and 2NT only directly over a
/// weak two and a pass or a double.
pub(crate) fn may_ask(bids: &[Bid]) -> bool {
    matches!(bids, [.., ASK] | [.., Bid::NT(1 | 2), Bid::Pass, GERBER] | [.., Bid::Suit(2, _), Bid::Pass | Bid::Double, FEATURE])
}

/// The suit that an ask after `history` counts key cards in: the last suit
/// that the seat to call or partner has bid and the other has bid too.
/// `None` if our side has agreed no suit.  (Partner's last suit would be
/// asked in without support, as the judgement counts the table's forcing
/// bids as contracts, which undervalues exploring.)
pub(crate) fn agreed_suit(history: &[Bid]) -> Option<Suit> {
    let n = history.len();
    // Our side's calls, the latest first, each with whether it is the
    // seat's own (four calls back) or partner's (two calls back).
    let ours: Vec<(bool, Suit)> = (0..n)
        .rev()
        .filter(|i| (n - i).is_multiple_of(2))
        .filter_map(|i| match history[i] {
            Bid::Suit(_, suit) => Some(((n - i).is_multiple_of(4), suit)),
            _ => None,
        })
        .collect();
    ours.iter().find(|&&(mine, suit)| ours.iter().any(|&(other, s)| other != mine && s == suit)).map(|&(_, suit)| suit)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ai::datagen::parse_call;
    use bridge_deck::Cards;

    fn hand(cards: &str) -> HandValuation {
        cards.parse::<Cards>().unwrap().values()
    }

    fn auction(calls: &str) -> Vec<Bid> {
        calls.split_whitespace().map(|c| parse_call(c).unwrap()).collect()
    }

    /// The booklet says what each table's judgement asks by, and that SAYC
    /// and 2/1 ask with Gerber over partner's notrump.
    #[test]
    fn the_booklet_says_how_each_table_asks() {
        use crate::ai::Convention;
        use display_as::{format_as, UTF8};
        let words = |table: &Convention| -> String {
            table.explanations().iter().flat_map(|e| std::iter::once(e.title.to_string()).chain(e.paragraphs.iter().map(|p| format_as!(UTF8, p).into_string()))).collect::<Vec<_>>().join("\n")
        };
        let (sayc, two_over_one, sheets) = (words(&Convention::sayc()), words(&Convention::two_over_one()), words(&Convention::sheets()));
        assert!(sayc.contains("by Blackwood.") && sayc.contains("5♣ 0 or 4"), "{sayc}");
        assert!(sayc.contains("With no suit agreed, 4NT asks for aces all the same"), "{sayc}");
        assert!(two_over_one.contains("by Key-card Blackwood 1430") && two_over_one.contains("5♥ 2 or 5 without the queen of trumps"), "{two_over_one}");
        assert!(sheets.contains("by Key-card Blackwood 1430"), "{sheets}");
        for (name, text) in [("sayc", &sayc), ("two_over_one", &two_over_one)] {
            assert!(text.contains("asks for aces instead, by Gerber") && text.contains("4♦ 0 or 4"), "{name}: {text}");
        }
        assert!(!sheets.contains("Gerber"), "{sheets}");
    }

    #[test]
    fn steps_of_each_scheme() {
        // Two key cards in spades without the queen: the ace of clubs and
        // the king of spades.
        let two = hand("♠K432♥5432♦32♣A32");
        assert_eq!(Scheme::KeyCards1430.step(&two, Some(Suit::Spades)), 2);
        assert_eq!(Scheme::KeyCards0314.step(&two, Some(Suit::Spades)), 2);
        assert_eq!(Scheme::Aces.step(&two, Some(Suit::Spades)), 1);
        // With the queen of trumps too.
        let with_queen = hand("♠KQ43♥5432♦32♣A32");
        assert_eq!(Scheme::KeyCards1430.step(&with_queen, Some(Suit::Spades)), 3);
        // Hearts as trumps: the king of spades is no key card.
        assert_eq!(Scheme::KeyCards1430.step(&two, Some(Suit::Hearts)), 0);
        assert_eq!(Scheme::KeyCards0314.step(&two, Some(Suit::Hearts)), 1);
        // All four aces answer as none.
        let four = hand("♠A432♥A432♦A2♣A32");
        assert_eq!(Scheme::Aces.step(&four, Some(Suit::Spades)), 0);
        assert_eq!(Scheme::KeyCards1430.step(&four, Some(Suit::Clubs)), 0);
        // Four aces and the king of trumps are all five key cards, which
        // answer as two.
        let five = hand("♠AK32♥A432♦A2♣A32");
        assert_eq!(Scheme::KeyCards1430.step(&five, Some(Suit::Spades)), 2);
    }

    #[test]
    fn every_hand_fits_its_own_step() {
        for cards in ["♠K432♥5432♦32♣A32", "♠KQ43♥5432♦32♣A32", "♠A432♥A432♦A2♣A32", "♠AKQ4♥AK32♦A2♣A32", "♠5432♥5432♦32♣432"] {
            let v = hand(cards);
            for scheme in [Scheme::Aces, Scheme::KeyCards1430, Scheme::KeyCards0314] {
                for trumps in Suit::ALL {
                    let step = scheme.step(&v, Some(trumps));
                    assert!(scheme.fits(step, Some(trumps)).iter().any(|f| f.holds(&v)), "{cards} {scheme:?} {trumps:?} step {step}");
                    for other in (0..4).filter(|&s| s != step) {
                        assert!(!scheme.fits(other, Some(trumps)).iter().any(|f| f.holds(&v)), "{cards} {scheme:?} {trumps:?} fits step {other} too");
                    }
                }
            }
        }
    }

    /// A deal that the judgement of the Sheets table asks on: North has
    /// agreed spades with South and holds three key cards; South answers
    /// two with the queen, North bids the small slam (the grand makes only
    /// 12 tricks double dummy, one club or a ruff short), and South passes it.
    #[test]
    fn it_asks_answers_and_places() {
        use crate::ai::{Convention, Hand};
        let table = Convention::sheets();
        let south: Hand = "♠KQJ8♥AJ87♦64♣K82".parse::<Cards>().unwrap().into();
        let north: Hand = "♠A9532♥3♦AK5♣A1054".parse::<Cards>().unwrap().into();
        let mut bids = auction("1C P 1S P 1N P 3N P 4S P");
        for (hand, call) in [(&north, "4N"), (&south, "5S"), (&north, "6S"), (&south, "P")] {
            assert_eq!(table.bid_for(&bids, hand), parse_call(call).unwrap(), "after {bids:?}");
            bids.extend([parse_call(call).unwrap(), Bid::Pass]);
        }
        // In 2/1, whose sorted table splits the judgement's entry by bid,
        // where 5C is a game, partner still answers:
        // one key card, the ace of diamonds.
        let two_over_one = Convention::two_over_one();
        let partner: Hand = "♠Q95♥9♦AT6432♣KQ3".parse::<Cards>().unwrap().into();
        assert_eq!(two_over_one.bid_for(&auction("1S P 1N P 2H P 4S P 4N P"), &partner), Bid::Suit(5, Suit::Clubs));
        // Without the ask, the same table does not bid 4NT.
        let without = Convention::sheets_with(None);
        assert_ne!(without.bid_for(&auction("1C P 1S P 1N P 3N P 4S P"), &north), ASK);
    }

    #[test]
    fn the_agreed_suit() {
        // The seat opened 1H and partner raised: hearts.
        assert_eq!(agreed_suit(&auction("1H P 3H P")), Some(Suit::Hearts));
        // The seat opened 1S, partner bid 2C and then raised spades.
        assert_eq!(agreed_suit(&auction("1S P 2C P 2D P 3S P")), Some(Suit::Spades));
        // The last suit both have bid.
        assert_eq!(agreed_suit(&auction("1S P 2H P 3H P 4S P")), Some(Suit::Spades));
        // Nothing agreed, and the opponents' suits count for nothing.
        assert_eq!(agreed_suit(&auction("1S 2H 3C 3H")), None);
        assert_eq!(agreed_suit(&auction("1H P 3C P 3H P")), None);
    }
}
