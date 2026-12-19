//! Judgement: once somebody has bid, a table's `Judged` entry weighs passing,
//! which leaves the last contract, the opponents' or partner's, against each
//! natural bid in a suit or notrump, up to game or of a slam, that nothing
//! else in the table describes, by the chances of the points formula
//! ([`super::points_formula`]), and fits the hand with which its call is the
//! best ([`Situation`]).  When partner's last bid forces, it does not pass:
//! it weighs only games and slams, and when it would rather pass, it leaves
//! the call to the rest of the table, but when nothing there fits, it makes
//! the best of its bids below game ([`Situation::forced_bid`]).
//!
//! For the hand that the seat holds, the judgement deals partner's hand
//! [`DEALT`] times from the cards that the seat does not hold, each fitting
//! what the calls have shown of the three hands that it cannot see
//! ([`Situation::partners`]).  Each contract's tricks are spread as the
//! chances of the points sheet give them for the seat's hand and each of
//! partner's, and a call's score is the IMPs it is expected to gain over passing,
//! averaged over partner's hands, each contract as if it were the last.  The
//! opponents' contract counts without its overtricks, since strength that
//! takes them would be shown by bidding on, and the judgement weighs again
//! when it is.  Partner's contract counts with them, and when a bid is in
//! its strain, the two contracts take the same tricks.  A game or slam
//! of ours that fails is scored doubled once the opponents have shown any
//! strength, and nothing else of ours is.  A doubled contract that passing
//! leaves counts doubled where the double would stay ([`Standing::times`]).
//! A contract of ours is scored [`CAUTION`] IMPs worse when it goes down, so
//! the judgement would rather make its contracts than gain the most.  A raise
//! of partner's contract below game invites ([`invites`]); the opponents'
//! further calls and partner's other ones are left out.
//!
//! Slams are counted for slams ([`SLAM_WEIGHTS`]), with no chance of one
//! that has more quick losers than it can spare against anything partner's
//! calls allow, and each is weighed against the contract below it in its
//! strain ([`Situation::weigh_slams`]).
//!
//! What each bid means is read from the auction dealt once, as anybody can,
//! knowing none of the seat's cards ([`Situation::public`]): [`SEATS`] deals
//! of all four hands, each fitting what the calls have shown of each.  The
//! seat's hands in those deals, each weighed against partner's hands in the
//! first [`DEALT`] of them, say what each bid means
//! ([`Situation::making`]): the hands with which the judgement makes it.
//! A bid shows its length and the fewest to the most high-card points of
//! those hands, and the judgement makes it only with a hand whose points are
//! among theirs ([`Situation::choose`]).  It probably shows the mean of
//! their points less and plus their standard deviation, about the middle two
//! thirds of them ([`Situation::probable`]): that is what people are told
//! it shows, and the told judgement counts partner by the same mean and
//! standard deviation ([`Situation::points`]), while hands are dealt to fit
//! the whole range.  After our judged bid and a pass,
//! partner weighs passing against raising it.  Those deals, and so
//! what a bid means, depend on the auction alone, so the robot, partner and
//! the advice all read a bid the same way.  The responder knows its own
//! cards, so it weighs against hands dealt for the bidder from the others,
//! those with which the judgement makes the bid ([`Situation::partners`]):
//! each is counted with the responder's, and the two hands' lengths give the
//! fit.

pub(crate) use super::points_formula::Part;
use super::dealing::{deal, deal_three};
use super::knowledge::{imps, score, score_times};
use super::datagen::{game_in, STRAINS};
use super::points_formula::people::{people_chance, people_count, people_parts, people_threshold, PeopleParts, Told};
use super::points_formula::{chance_at, count_by, fewest_quick_losers, game_tricks, own_count, parts_by, short_halves, slam_chance_at, slam_threshold, threshold, Counting, Play, SLAM_WEIGHTS, WEIGHTS};
use super::rules::{trump, Kind as ContractKind};
use super::{Convention, Forcing, Hand};
use crate::{bid_follows, Bid};
use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::SeedableRng;
use std::collections::HashMap;
use std::hash::{Hash, Hasher};
use std::sync::{Arc, Mutex, OnceLock};

/// How many IMPs the judgement counts against a contract of ours that goes
/// down, beyond what it scores.  At 0 it bids to gain the most IMPs, and
/// then goes down in about a third of its contracts, which is little fun for
/// a partner; at 3, in about a quarter, for about a quarter of an IMP an
/// auction against opponents who do not double, and a gain of half that
/// against opponents who double what goes two down.
pub(crate) const CAUTION: f64 = 3.0;

/// The judgement weighs a slam only when it expects it to make at least this
/// often.  A slam takes more than half the time to be worth bidding over its
/// game, so this changes none of those choices; it keeps slams from being bid
/// as sacrifices.
const SLAM_HOPE: f64 = 0.4;

/// The judgement looks for a slam in a strain only when its count could be at
/// least this: the seat's own, partner's mean high-card points and trumps
/// beyond three, and any short suit that partner has shown.  Every small
/// slam's threshold is 28 or more (with ten trumps), and a slam makes
/// [`SLAM_HOPE`] of the time a quarter of its width below it, so below this
/// none does, and counting each of partner's hands for one is wasted.
const SLAM_COUNT: f64 = 27.0;

/// How many of partner's hands the judgement weighs against: those dealt
/// from the cards that the seat does not hold, or in reading a bid, those of
/// the first deals of the auction.
const DEALT: usize = 200;

/// How many deals of the auction the judgement makes, each giving one of
/// the seat's own hands, by which its bids are read: more than partner's
/// hands, since a bid that only a few hands make is read from those few.
const SEATS: usize = 1000;

/// How many shuffles the judgement tries at most, each in every order of
/// its hands and suits that the calls tell apart ([`deal`]), of which the
/// deals that fit what the calls have shown are kept, which finds a handful
/// even when only one deal in a million fits.
const SHUFFLES: usize = 20_000;

/// How many deals the judgement tries for each of partner's hands that it
/// wants for a hand that the seat holds, at most, of which those that fit
/// what the calls have shown are kept: 20,000 in all, a few milliseconds,
/// which finds a handful even when only one deal in a few thousand fits.
const ATTEMPTS: usize = 100;

/// The fewest of the bidder's hands that a response is weighed against, if
/// dealing finds them: while fewer are found, it deals again, up to
/// [`DEALINGS`] times in all.
const ENOUGH: usize = 20;
const DEALINGS: usize = 5;

/// How many hands a situation remembers its call, and partner's hands, for
/// before it forgets them all.
const REMEMBERED: usize = 1000;

/// A call weighed: the call, the contract it leaves (ours unless the call
/// is a pass), the chance that the contract makes, and the IMPs that the
/// call is expected to gain over passing, less [`CAUTION`] for each chance
/// of going down that it adds.  For an invitation, the chance and the IMPs
/// are of the contract that partner leaves.
#[derive(Clone, Debug)]
pub(crate) struct Weighed {
    pub(crate) call: Bid,
    pub(crate) contract: Bid,
    pub(crate) chance: f64,
    pub(crate) score: f64,
    /// The declaring side's count for the contract.
    pub(crate) count: f64,
}

impl Weighed {
    /// `call`, leaving `contract`, with nothing yet counted.
    fn new(call: Bid, contract: Bid) -> Weighed {
        Weighed { call, contract, chance: 0.0, score: 0.0, count: 0.0 }
    }

    /// Counts `share` of one hand's `chance`, `score` and `count` into the
    /// means.
    fn add(&mut self, share: f64, chance: f64, score: f64, count: f64) {
        self.chance += share * chance;
        self.score += share * score;
        self.count += share * count;
    }
}

/// What the judgement, as a table's entry makes it ([`Convention::Judging`]),
/// knows of the auction, worked out once for it: the contract that passing
/// leaves, what the calls have shown of the four hands, and the calls that
/// it weighs, passing and each legal bid up to game or of a slam that no
/// other entry describes: in a suit or notrump, or in response to partner's
/// judged bid, its raises.  It deals from a seed of the auction
/// (and for the seat's own hand, of the hand too), so that partner,
/// replaying the auction, and the advice see what the robot does.
#[derive(Debug)]
pub struct Situation {
    /// The contract that passing leaves: the opponents', or partner's.
    standing: Bid,
    /// Whether `standing` is partner's.
    ours: bool,
    /// Whether anybody has doubled `standing`.
    doubled: bool,
    /// How many times over passing counts `standing`: 2 doubled or 4
    /// redoubled where the double would stand ([`Standing::times`]), and
    /// otherwise 1.
    times: i32,
    /// Whether the judgement may pass: not when partner's bid forces, nor
    /// when the pass would end the auction ([`weighs`]).
    passable: bool,
    /// Whether partner's bid forces the seat to bid ([`forced`]), so that
    /// the judgement chooses only whether to bid a game or a slam, and makes
    /// the best of its bids as the table's last resort.
    forced: bool,
    /// How many IMPs a contract of ours that goes down counts against a
    /// call, as the table's `Judged` entry has it ([`CAUTION`]).
    caution: f64,
    /// Whether the judgement counts partner as the calls have told it
    /// ([`Opposite::Told`]) rather than over partner's hands dealt to fit
    /// them.
    told: bool,
    /// The least and the most that the calls have shown of the hands on the
    /// left, partner's, on the right and the seat's own.
    shown: [(HandValuation, HandValuation); 4],
    /// For the hands on the left, partner's and on the right, the mean and
    /// standard deviation of the points of the hands that make the last of
    /// their bids that are the judgement's ([`Situation::points`]), which
    /// the judgement counts partner by when it counts partner as told, and
    /// the advice by when it counts as people do.
    judged: [Option<(f64, f64)>; 3],
    calls: Vec<Bid>,
    /// A seed of the auction, for dealing it.
    seed: u64,
    /// The call that the judgement makes with each hand asked about so far.
    best: Mutex<HashMap<Cards, Bid>>,
    /// The hands dealt from the cards that each hand asked about so far
    /// does not hold ([`Situation::partners`]).
    dealt: Mutex<HashMap<Cards, Arc<Deals>>>,
    /// The invitation that a raise makes ([`Situation::invitation`]), found
    /// once, as it depends on the situation alone.
    invitation: OnceLock<Option<Invitation>>,
    /// The auction's deals ([`Situation::public`]), once they are dealt.
    public: OnceLock<Public>,
    /// The call that the judgement makes with each of the seat's hands in
    /// them ([`Situation::chosen`]), once they are worked out.
    chosen: OnceLock<Vec<Bid>>,
    /// What each of the seat's earlier calls showed of its hand, oldest
    /// first, which [`Situation::making_hands`] may leave out.
    own_calls: Vec<(HandValuation, HandValuation)>,
    /// The hands that make a call, and whether that counts those that go
    /// past a game to a slam ([`Situation::making_hands`]), once found.
    made_by: Mutex<Vec<Made>>,
    /// What a penalty double of the opponents' contract is weighed by, if
    /// the judgement weighs one.
    against: Option<Against>,
    kind: Kind,
}

/// Hands dealt to fit an auction: partner's, and in each of those deals the
/// opponents' on the right and on the left.  It reads as partner's hands.
#[derive(Clone, Debug, Default)]
pub(crate) struct Deals {
    partners: Vec<HandValuation>,
    opponents: Vec<[HandValuation; 2]>,
    /// Whether every hand fits what its calls have shown, rather than
    /// looser bounds, when none could be dealt to fit them all.
    fitted: bool,
}

impl std::ops::Deref for Deals {
    type Target = [HandValuation];
    fn deref(&self) -> &[HandValuation] {
        &self.partners
    }
}

impl Deals {
    /// The deals of the three other hands as [`deal_three`] gives them, in
    /// the order partner, right, left.
    fn from_three(deals: Vec<[HandValuation; 3]>) -> Deals {
        let (partners, opponents) = deals.into_iter().map(|[partner, right, left]| (partner, [right, left])).unzip();
        Deals { partners, opponents, fitted: true }
    }

    /// The opponents' hands, if a penalty double may be weighed by them: a
    /// double rests on their hands alone, so not when they could not be
    /// dealt to fit their calls, nor when fewer than [`ENOUGH`] deals are
    /// left of those that make their bids.
    fn for_doubling(&self) -> Option<&[[HandValuation; 2]]> {
        (self.fitted && self.opponents.len() >= ENOUGH).then_some(&self.opponents)
    }

    /// The deals in which `keep` holds of partner's hand and the opponents'.
    fn kept(&self, keep: &mut Keep<'_>) -> Deals {
        let (partners, opponents) = self.partners.iter().zip(&self.opponents).filter(|(p, o)| keep(p, o)).map(|(p, o)| (*p, *o)).unzip();
        Deals { partners, opponents, fitted: self.fitted }
    }

    /// Adds the deals of `more`.
    fn extend(&mut self, more: Deals) {
        self.partners.extend(more.partners);
        self.opponents.extend(more.opponents);
    }
}

/// Whether to keep a deal of partner's hand and the opponents' on the right
/// and on the left ([`Situation::keep`]).
type Keep<'a> = Box<dyn FnMut(&HandValuation, &[HandValuation; 2]) -> bool + 'a>;

/// What a penalty double of the opponents' contract is weighed by: their
/// contract is counted as they count it, from their two hands dealt to fit
/// the auction, by the declarer, the first of them to name its strain; and
/// as their last bids were chosen with their hands, only the deals in which
/// they would have made those bids are kept, as a response to partner's
/// judged bid keeps partner's hands ([`Situation::partners`]).  So a game
/// that they bid on shape is counted with the shape that it takes, which no
/// count of our hands sees, and a contract that the rules placed, which
/// shows nothing to partner, with the strength that it was placed with.
#[derive(Debug)]
struct Against {
    /// Whether the opponent on the left declares their contract, rather than
    /// the one on the right.
    left_declares: bool,
    /// How the last bids of the opponents on the right and on the left were
    /// made, where that says more than their table entries show.
    made: [Option<Maker>; 2],
}

/// How an opponent's bid was made ([`Against`]).
#[derive(Debug)]
enum Maker {
    /// By the judgement, in the situation of the auction.
    Judged(Bid, Arc<Situation>),
    /// By the contract rules, with hands within these bounds, which a
    /// placement does not show (`Convention::Contracted`).
    Placed(HandValuation, HandValuation),
}

/// Something of partner's that may be held to no more than the calls have
/// promised of it ([`Situation::if_partner_held`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Held {
    /// Partner's points, in each count that the calls have promised any in,
    /// or if in none, the high-card points.
    Points,
    /// Partner's cards in a suit.
    Length(Suit),
}

/// Which judgement a situation weighs.
#[derive(Debug)]
enum Kind {
    /// Passing, and so leaving the last contract, the opponents' or
    /// partner's, against our bids, for partner's hands dealt to fit the
    /// auction.
    Compete,
    /// Partner's judged bid, made in `bidder`, stands: passing against
    /// raising it, for the hands with which partner made it.
    Respond { bidder: Arc<Situation> },
}

/// The hands that make a call: the call, whether it counts a game's hands
/// that go on to a slam, and the hands ([`Situation::making_hands`]).
type Made = (Bid, bool, Arc<Vec<HandValuation>>);

/// The deals of an auction as anybody can make them ([`Situation::public`]):
/// the values of partner's hand and of the seat's in each.
#[derive(Debug)]
struct Public {
    /// Partner's hands, with the opponents' in the same deals.
    partners: Deals,
    seats: Vec<HandValuation>,
    /// The fraction of the deals tried that fit what the calls have shown:
    /// how likely the auction's bounds are, of all deals.  Of the bounds
    /// that the deals fit: when none fit them all, the looser ones that
    /// were dealt instead.
    #[expect(dead_code, reason = "nothing reads it yet")]
    fraction: f64,
}

/// The last contract of an auction, which passing leaves.
#[derive(Clone, Copy, Debug)]
struct Standing {
    bid: Bid,
    /// Whether it is our side's.
    ours: bool,
    /// Whether anybody has doubled it.
    doubled: bool,
    /// How many times over it counts if the seat passes: 2 doubled or 4
    /// redoubled where the double would stand, and otherwise 1.  The double
    /// of their contract is our side's, and stands; that of ours stands only
    /// when the pass ends the auction, since otherwise the doubler's partner
    /// still has to call, and a double for takeout is not left in.
    times: i32,
}

/// The contract that passing leaves after `history`, if the judgement weighs
/// the calls after it: anybody has bid one.
fn standing(history: &[Bid]) -> Option<Standing> {
    let n = history.len();
    let last = history.iter().rposition(|b| b.is_contract())?;
    let after = &history[last + 1..];
    let ours = (n - last).is_multiple_of(2);
    let doubled = after.contains(&Bid::Double);
    let stands = !ours || history.ends_with(&[Bid::Pass, Bid::Pass]);
    let times = if !(doubled && stands) {
        1
    } else if after.contains(&Bid::Redouble) {
        4
    } else {
        2
    };
    Some(Standing { bid: history[last], ours, doubled, times })
}

/// Whether partner's contract, which stands after `history`, forces the seat
/// to bid: partner's last bid forces, or our side has forced to game and
/// the contract is below it.
fn forced(table: &Convention, history: &[Bid]) -> bool {
    table.check_forcing(&history[..history.len() - 1]) >= Forcing::Forcing || table.game_forced_after(history)
}

/// Whether `bid` is a game: 3NT, four of a major or five of a minor.
fn is_game(bid: Bid) -> bool {
    bid.level().is_some_and(|level| level + 6 == game_tricks(trump(bid)))
}

/// What the judgement counts of the chance that their contract goes down,
/// when it weighs a double of it: the chances are estimates, and a double
/// rests on the contract failing, so it counts only this part of that
/// chance, which makes it the rarer.  (Counting only this part of the chance
/// that it makes, when weighing a sacrifice, gained nothing on the test deals:
/// +4.19 and +4.25 IMPs a changed auction with or without, +1.55 and +1.48 a
/// deal.)
const DOUBT: f64 = 0.7;

/// [`DOUBT`], for the tests to try others.
fn doubt() -> f64 {
    #[cfg(test)]
    if let Ok(doubt) = std::env::var("DOUBT") {
        return doubt.parse().unwrap();
    }
    DOUBT
}

/// The chances that the declaring side takes at least each number of
/// tricks, `at_least`, when a contract that needs `need` of them is counted
/// to make with the chance `made` instead of the one they give: the chances
/// of the tricks short of it, and of those that make it, are each kept in
/// the proportions they had.
fn making(at_least: &[f64], need: usize, made: f64) -> Vec<f64> {
    let at_need = at_least.get(need).copied().unwrap_or(0.0);
    let (down, down_now) = (1.0 - at_need, 1.0 - made);
    at_least
        .iter()
        .enumerate()
        .map(|(tricks, &chance)| match tricks {
            _ if at_need <= 0.0 || down <= 0.0 => chance,
            t if t <= need => 1.0 - (1.0 - chance) * down_now / down,
            _ => chance * made / at_need,
        })
        .collect()
}

/// [`making`] with the chance of going down counted [`DOUBT`] as great as
/// they give it, for a double.
fn doubted(at_least: &[f64], need: usize) -> Vec<f64> {
    let down = 1.0 - at_least.get(need).copied().unwrap_or(0.0);
    making(at_least, need, 1.0 - doubt() * down)
}

/// Whether a double after `history`, of the contract `bid`, is for penalty
/// where no other entry describes it: of a game or more, or when somebody has
/// redoubled.  A double of a part-score is understood as for takeout.
fn doubles_for_penalty(history: &[Bid], bid: Bid) -> bool {
    !up_to_game(bid) || is_game(bid) || history.contains(&Bid::Redouble)
}

/// Whether `bid` is a bid in a suit or notrump up to game.
fn up_to_game(bid: Bid) -> bool {
    bid.level().is_some_and(|level| level + 6 <= game_tricks(trump(bid)))
}

/// Whether `bid` is a small or a grand slam.
pub(crate) fn is_slam(bid: Bid) -> bool {
    ContractKind::of(bid) >= ContractKind::SmallSlam
}

/// The most tricks that the count up to game says anything of in `strain`:
/// eleven in a suit and nine at notrump.  A contract that needs more is
/// counted by the count for slams as well ([`trick_chances`]).
fn most_counted(suit: bool) -> usize {
    if suit { 11 } else { 9 }
}

/// Whether `contract` needs more tricks than [`most_counted`].
fn beyond_count(contract: Bid) -> bool {
    contract.level().is_some_and(|level| level + 6 > most_counted(trump(contract).is_some()))
}

/// Whether a slam of `tricks` tricks has fewer to spare than the quick
/// `losers`.
fn too_many_losers(tricks: usize, losers: usize) -> bool {
    tricks >= 12 && tricks + losers > 13
}

/// What a penalty double after `history` of the opponents' contract `bid` is
/// weighed by ([`Against`]).
fn against(table: &Convention, history: &[Bid], bid: Bid) -> Against {
    let n = history.len();
    // The opponents on the right and on the left called 1 and 3 calls
    // before the seat, and 4 calls before each of those.
    let theirs = |i: usize| (n - i) % 4 == 1 || (n - i) % 4 == 3;
    let strain = trump(bid);
    let first = (0..n).find(|&i| theirs(i) && history[i].level().is_some() && trump(history[i]) == strain).expect("their contract was bid by one of them");
    let made = [1, 3].map(|back| {
        let last = (0..n).rev().find(|&i| (n - i) % 4 == back && history[i].level().is_some())?;
        match table.refine(&history[..=last])? {
            Convention::Judging { call, situation, .. } => Some(Maker::Judged(call, situation)),
            Convention::Contracted { min, max, .. } => Some(Maker::Placed(min, max)),
            _ => None,
        }
    });
    Against { left_declares: (n - first) % 4 == 3, made }
}

/// The bid of partner's that the seat to call after `history` would respond
/// to, if partner's last call was a bid that the judgement made against the
/// opponents ([`Kind::Compete`]), below game, and the opponent on the right
/// has passed it; with the situation that partner bid in.
fn responding(table: &Convention, history: &[Bid]) -> Option<(Bid, Arc<Situation>)> {
    let n = history.len();
    if n < 2 || history[n - 1] != Bid::Pass {
        return None;
    }
    let call = history[n - 2];
    if !up_to_game(call) || is_game(call) {
        return None;
    }
    match table.refine(&history[..n - 1])? {
        Convention::Judging { situation, .. } if matches!(situation.kind, Kind::Compete) => Some((call, situation)),
        _ => None,
    }
}

/// Whether the judgement weighs the last of `bids`: a legal call after an
/// auction that it weighs ([`standing`]), except the pass that would end the
/// auction with the opponents' contract ([`passes_out`]) and a pass of
/// partner's bid when it forces ([`forced`]); and in response to partner's
/// judged bid, only passing and raising it in its strain.  It still weighs
/// its bids against passing where it may not pass, and when it would rather
/// pass, it bids only a game or a slam that makes more often than not, and
/// otherwise leaves the call to the table's other entries
/// ([`Situation::decide`]); but over partner's forcing bid, when none of
/// those fits, it makes the best of its bids ([`Situation::forced_bid`]).
pub(crate) fn weighs(table: &Convention, bids: &[Bid]) -> bool {
    let Some((&call, history)) = bids.split_last() else { return false };
    if !bid_follows(history, call) {
        return false;
    }
    match standing(history) {
        None => false,
        Some(s) if !s.ours => !(call == Bid::Pass && passes_out(history)),
        Some(_) if call == Bid::Pass => !forced(table, history),
        Some(_) => call.same_suit(history[history.len() - 2]) || responding(table, history).is_none(),
    }
}

/// Whether a pass after `history` would end the auction.  The judgement
/// does not take that pass for its own: it never doubles, and the table's
/// last resort there may be a double.
fn passes_out(history: &[Bid]) -> bool {
    history.len() >= 3 && history.ends_with(&[Bid::Pass, Bid::Pass]) && history[history.len() - 3].is_contract()
}

impl Situation {
    /// The situation after `history`, as `table` reads it, if the judgement
    /// weighs it ([`standing`]), weighing passing and those of `calls` that
    /// are bids in a suit or notrump up to game or of a slam.
    ///
    /// Or, when partner's last call was a bid of the judgement's and the
    /// opponent on the right has passed it, the situation in which the
    /// judgement weighs passing against those of `calls` that raise it.
    pub(crate) fn new(table: &Convention, history: &[Bid], calls: Vec<Bid>) -> Option<Situation> {
        let Standing { bid, ours, doubled, times } = standing(history)?;
        let forced = ours && forced(table, history);
        let passable = if ours { !forced } else { !passes_out(history) };
        let (standing, kind) = match if ours { responding(table, history) } else { None } {
            Some((bid, bidder)) => (bid, Kind::Respond { bidder }),
            None => (bid, Kind::Compete),
        };
        // The hands on the left, partner's, on the right and the seat's own
        // called 3, 2, 1 and 4 calls before the seat.
        let shown = [3, 2, 1, 0].map(|back| table.shown_bounds(history, back));
        let (caution, told) = table.judgement();
        let judged = [3, 2, 1].map(|back| table.judged_points(history, back));
        let calls: Vec<Bid> = std::iter::once(Bid::Pass)
            .chain(calls.into_iter().filter(|&b| if b == Bid::Double { !ours && !told && doubles_for_penalty(history, bid) } else { up_to_game(b) || is_slam(b) }))
            .collect();
        let against = calls.contains(&Bid::Double).then(|| against(table, history, bid));
        let mut hasher = std::hash::DefaultHasher::new();
        format!("{history:?}").hash(&mut hasher);
        Some(Situation { standing, ours, doubled, times, passable, forced, caution, told, shown, judged, calls, seed: hasher.finish(), best: Mutex::default(), dealt: Mutex::default(), invitation: OnceLock::new(), public: OnceLock::new(), chosen: OnceLock::new(), own_calls: table.own_calls(history), made_by: Mutex::default(), against, kind })
    }

    /// Partner's likely high-card points when the seat holds `hand`: the
    /// mean of partner's hands dealt from the cards it does not hold
    /// ([`Situation::partners`]).
    pub(crate) fn partner_hcp(&self, hand: &Hand) -> f64 {
        let partners = self.partners(hand.cards);
        partners.iter().map(|p| f64::from(p.hcp)).sum::<f64>() / partners.len().max(1) as f64
    }

    /// Each call that the judgement weighs for `hand`, passing first, with
    /// the IMPs it is expected to gain over passing.  Against the opponents
    /// ([`Situation::weigh_over`]), our bids are those it may make by their
    /// length ([`Situation::length_bounds`]): in notrump, and in suits where
    /// the hand has six cards, or where it and partner's fewest shown make
    /// eight; for each of partner's hands dealt from the cards that the hand
    /// does not hold ([`Situation::partners`]), each
    /// contract's tricks are spread as the chances of the points sheet give
    /// them, from none to eleven or more (nine at notrump), ours and theirs
    /// apart, and the chances, scores and counts are the means over
    /// partner's hands.  In response to partner's judged bid, it weighs
    /// raising it ([`Situation::weigh_raises`]).
    pub(crate) fn weigh(&self, hand: &Hand) -> Vec<Weighed> {
        self.weigh_without(hand, None)
    }

    /// The least that partner's calls have shown.
    pub(crate) fn promised(&self) -> &HandValuation {
        &self.shown[1].0
    }

    /// The cards that partner probably holds in `suit` when the seat holds
    /// `hand`: the median of partner's hands, and no fewer than partner's
    /// calls show.
    pub(crate) fn likely(&self, hand: &Hand, suit: Suit) -> u8 {
        let mut lengths: Vec<u8> = self.partners(hand.cards).iter().map(|p| p.length[suit]).collect();
        lengths.sort_unstable();
        lengths.get(lengths.len() / 2).copied().unwrap_or(0).max(self.promised().length[suit])
    }

    /// The threshold of our `contract` with the trumps that partner probably
    /// has.
    pub(crate) fn likely_threshold(&self, hand: &Hand, contract: Bid) -> Option<i32> {
        let fit = trump(contract).map(|suit| usize::from(hand.length[suit] + self.likely(hand, suit)));
        let of = if is_slam(contract) { slam_threshold } else { threshold };
        of(Play::Real, true, fit, contract.level()? + 6)
    }

    /// The call that the judgement would make with `hand` instead of `call`
    /// if partner held no more than the calls have promised of each of
    /// `held`, and by how many IMPs it would then count it better than
    /// `call`: it weighs as it does, against partner's hands dealt so.  A
    /// slam that is no longer worth weighing is worse without bound.  `None`
    /// if it would still make `call`, or no such hand is dealt.
    pub(crate) fn if_partner_held(&self, hand: &Hand, held: &[Held], call: Bid) -> Option<(Bid, f64)> {
        let (min, mut max) = self.shown[1];
        for &what in held {
            match what {
                Held::Points => {
                    let none = !min.shows_points();
                    let counts = [(min.hcp, &mut max.hcp), (min.lhcp, &mut max.lhcp), (min.shcp2, &mut max.shcp2)];
                    for (promised, most) in counts {
                        if promised > 0 {
                            *most = promised;
                        }
                    }
                    for suit in Suit::ALL {
                        if min.shcp_in[suit] > 0 {
                            max.shcp_in[suit] = min.shcp_in[suit];
                        }
                    }
                    if none {
                        max.hcp = 0;
                    }
                }
                Held::Length(suit) => max.length[suit] = min.length[suit],
            }
        }
        let partner = (min, max);
        let [left, _, right, _] = &self.shown;
        let any = (HandValuation::MIN, HandValuation::MAX);
        let mut hasher = std::hash::DefaultHasher::new();
        (self.seed, hand.cards).hash(&mut hasher);
        let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
        let mut cards: Vec<Card> = (Cards::ALL - hand.cards).into_iter().collect();
        let mut deals = deal_three(&mut cards, [&partner, right, left], DEALT, DEALT * ATTEMPTS, &mut rng);
        if deals.is_empty() {
            deals = deal_three(&mut cards, [&partner, &any, &any], DEALT, DEALT * ATTEMPTS, &mut rng);
        }
        if deals.is_empty() {
            return None;
        }
        let deals = Deals::from_three(deals);
        let partners: Vec<Opposite> = deals.iter().map(Opposite::Dealt).collect();
        let weighed = match &self.kind {
            Kind::Compete => self.weigh_over(hand, &partners, deals.for_doubling(), None, &mut Worked::default()),
            Kind::Respond { .. } => self.weigh_raises(hand, &partners),
        };
        let instead = self.choose(&weighed, &hand.values);
        let score = |call: Bid| weighed.iter().find(|w| w.call == call).map(|w| w.score);
        let loss = score(call).map_or(f64::INFINITY, |made| score(instead).unwrap_or(0.0) - made);
        (instead != call).then_some((instead, loss))
    }

    /// What `part` adds to the declaring side's count of `contract`, ours if
    /// `ours`, for `hand`: the mean over partner's hands.  A contract above
    /// game ([`beyond_count`]) is told by the count for slams, which weighs
    /// parts that the count up to game does not.
    pub(crate) fn part(&self, hand: &Hand, part: Part, contract: Bid, ours: bool) -> f64 {
        let weights = if beyond_count(contract) { &SLAM_WEIGHTS } else { &WEIGHTS };
        let partners = self.partners(hand.cards);
        let adds = |p: &HandValuation| parts_by(weights, hand, p, &self.shown[1].1, trump(contract), ours).1[part as usize];
        partners.iter().map(adds).sum::<f64>() / partners.len() as f64
    }

    /// [`Situation::weigh`] with the count's `without` part left out, to tell
    /// whether it made the choice.
    pub(crate) fn weigh_without(&self, hand: &Hand, without: Option<Part>) -> Vec<Weighed> {
        self.with_partners(hand, |partners, opponents| match &self.kind {
            Kind::Compete => self.weigh_over(hand, partners, opponents, without, &mut Worked::default()),
            Kind::Respond { .. } => self.weigh_raises(hand, partners),
        })
    }

    /// `weigh` of the partners that the judgement weighs against for
    /// `hand`: partner as the calls have told it, or partner's hands dealt
    /// to fit them ([`Situation::partners`]), with the opponents' hands in
    /// the same deals.
    fn with_partners<T>(&self, hand: &Hand, weigh: impl FnOnce(&[Opposite<'_>], Option<&[[HandValuation; 2]]>) -> T) -> T {
        if self.told {
            let told = Told::new(&self.shown, &self.judged, hand);
            weigh(&[Opposite::Told(&told)], None)
        } else {
            let dealt = self.partners(hand.cards);
            weigh(&dealt.iter().map(Opposite::Dealt).collect::<Vec<_>>(), dealt.for_doubling())
        }
    }

    /// [`Situation::weigh_without`] where the seat competes, for a hand of
    /// values `mine`, all that the weighing needs of the hand, against
    /// `partners`.  What a pair of hands gives
    /// depends only on the counts and fits of the standing contract and ours, which
    /// come round again and again, so it is worked out once for each and
    /// kept in `worked`.  A penalty double is weighed by the opponents'
    /// hands in the same deals as `partners`, `opponents` ([`Against`]).
    fn weigh_over(&self, mine: &HandValuation, partners: &[Opposite<'_>], opponents: Option<&[[HandValuation; 2]]>, without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let share = 1.0 / partners.len() as f64;
        let (standing, ours) = (self.standing, self.ours);
        let doubling = self.opponents_have_shown_strength();
        let invitation = self.invitation();
        let mut pass = Weighed::new(Bid::Pass, standing);
        // A penalty double of their contract, which leaves it doubled, if
        // the opponents' hands could be dealt to weigh it by.
        let mut double = (self.calls.contains(&Bid::Double) && opponents.is_some()).then(|| Weighed::new(Bid::Double, standing));
        let mut bids: Vec<Weighed> = self
            .calls
            .iter()
            .filter(|&&call| call != Bid::Pass && call != Bid::Double && !is_slam(call) && self.long_enough(mine, call))
            .map(|&call| Weighed::new(call, call))
            .collect();
        // Which bids invite, as partner makes of them what it will.
        let invites: Vec<bool> = bids.iter().map(|w| invitation.is_some() && self.invites(w.call)).collect();
        let losers = self.standing_losers(mine);
        for (k, &partner) in partners.iter().enumerate() {
            let (standing_key, standing_count, &(standing_made, ref passed)) = self.passed_with(&mut worked.passed, mine, partner, without, losers, doubling);
            let risk = if ours { self.caution * (1.0 - standing_made) } else { 0.0 };
            pass.add(share, standing_made, -risk, standing_count);
            if let (Some(double), Some(opponents)) = (&mut double, opponents) {
                let (made, gain, count) = self.doubled(&mut worked.doubled, &opponents[k]);
                double.add(share, made, gain, count);
            }
            // Each strain's count, once for all its levels, the suits by
            // their number and notrump after them.
            let mut by_strain: [Option<f64>; 5] = Default::default();
            if ours {
                // Partner's contract is counted the same as our bids in its strain.
                by_strain[trump(standing).map_or(4, |suit| suit as usize)] = Some(standing_count);
            }
            // An invitation is what partner makes of it: the game, or the
            // raise itself.  Partner told is weighed apart, below.
            let accepted = match partner {
                Opposite::Dealt(dealt) => invitation.filter(|i| i.accepts(dealt)).map(|i| i.game),
                Opposite::Told(_) => None,
            };
            for (w, &invites) in bids.iter_mut().zip(&invites) {
                let strain = trump(w.call);
                let our_fit = partner.fit(mine, strain, true);
                if let (Opposite::Told(told), Some(invitation), true) = (partner, invitation, invites) {
                    // Partner told goes on to game with the upper half of
                    // its range and stops with the lower, each counted at
                    // its middle.
                    for (half, end) in [(-told.spread, w.call), (told.spread, invitation.game)] {
                        let count = self.counted(mine, Opposite::Told(&told.plus(half)), strain, true, without);
                        let (chance, gain) = self.gain_with(&mut worked.gains, end, doubling, (our_fit, count), standing_key, passed);
                        w.add(share / 2.0, chance, gain - self.caution * (1.0 - chance), count);
                    }
                    continue;
                }
                let count = *by_strain[strain.map_or(4, |suit| suit as usize)].get_or_insert_with(|| self.counted(mine, partner, strain, true, without));
                let end = if invites { accepted.unwrap_or(w.call) } else { w.call };
                let (chance, gain) = self.gain_with(&mut worked.gains, end, doubling, (our_fit, count), standing_key, passed);
                w.add(share, chance, gain - self.caution * (1.0 - chance), count);
            }
        }
        bids.extend(self.weigh_slams(mine, partners, without, worked));
        against_passing(std::iter::once(pass).chain(double).chain(bids).collect())
    }

    /// Whether a hand of values `mine` is long enough to bid `call`
    /// ([`Situation::length_bounds`]).
    fn long_enough(&self, mine: &HandValuation, call: Bid) -> bool {
        let (min, max) = self.length_bounds(call);
        mine.within(min, max)
    }

    /// What passing leaves with `partner`: its [`key`] in [`Worked`], the
    /// declarer's count up to game, and the chance that it makes with its
    /// outcomes that have a chance, which are kept in `worked`.  `losers` are
    /// those of [`Situation::standing_losers`].
    fn passed_with<'a>(
        &self,
        worked: &'a mut HashMap<u64, (f64, Outcomes), Mixed>,
        mine: &HandValuation,
        partner: Opposite<'_>,
        without: Option<Part>,
        losers: usize,
        doubling: bool,
    ) -> (u64, f64, &'a (f64, Outcomes)) {
        let (fit, count, slam) = self.standing_counts(mine, partner, without);
        let standing_key = key(fit, count) | slam.map_or(0, |slam| key(fit, slam) << 16 | (losers.min(3) as u64 + 1) << 32);
        let value = worked.entry(standing_key).or_insert_with(|| {
            let chances = self.standing_chances(self.ours, fit, count, slam, losers);
            let passed = self.standing_outcomes(doubling, &chances);
            // Most outcomes of a contract have no chance at all, as the
            // sheet's chances reach 0% and 100% eight points either side of a
            // threshold, so only the others are scored against each other.
            (made(&passed, self.standing), passed.into_iter().filter(|&(q, _)| q > 0.0).collect())
        });
        (standing_key, count, value)
    }

    /// A penalty double of their contract, with the opponents' hands
    /// `[right, left]` of one deal ([`Against`]): the chance that it makes,
    /// the IMPs that doubling gains over passing, and their count, kept in
    /// `worked` by their trumps and counts.  Their contract is counted as the
    /// declarer counts it, as ours is counted from the seat, with the dummy's
    /// short suits that the dummy's calls have shown, and above game with
    /// the quick losers of the two hands.  Doubled it takes the same tricks,
    /// weighed by those of [`doubted`].
    fn doubled(&self, worked: &mut HashMap<u64, (f64, f64, f64), Mixed>, &[right, left]: &[HandValuation; 2]) -> (f64, f64, f64) {
        let against = self.against.as_ref().expect("a double is weighed against the opponents' hands");
        let (declarer, dummy, dummy_shown) = if against.left_declares { (left, right, &self.shown[2].1) } else { (right, left, &self.shown[0].1) };
        let strain = trump(self.standing);
        let fit = fit_of(&declarer, &dummy, strain, true);
        let count = count_by(&WEIGHTS, &declarer, &dummy, dummy_shown, strain, true, None);
        let beyond = beyond_count(self.standing);
        let slam = beyond.then(|| count_by(&SLAM_WEIGHTS, &declarer, &dummy, dummy_shown, strain, true, None));
        let losers = if beyond { crate::ai::points_formula::quick_losers(&declarer, &dummy, strain) } else { 0 };
        let doubled_key = key(fit, count) | slam.map_or(0, |slam| key(fit, slam) << 16 | (losers.min(3) as u64 + 1) << 32);
        *worked.entry(doubled_key).or_insert_with(|| {
            let chances = self.standing_chances(true, fit, count, slam, losers);
            let need = self.standing.level().unwrap() + 6;
            let made = chances.get(need).copied().unwrap_or(0.0);
            let doubted = doubted(&chances, need);
            (made, same_tricks(&passed_outcomes(self.standing, 2, &doubted), &passed_outcomes(self.standing, 1, &doubted)), count)
        })
    }

    /// [`Situation::gain_over_passing`] of our `contract` by our trumps and
    /// count up to game in its strain, against the outcomes `passed` of the
    /// key `standing_key`, kept in `worked`.
    fn gain_with(
        &self,
        worked: &mut HashMap<u64, (f64, f64), Mixed>,
        contract: Bid,
        doubling: bool,
        (fit, count): (Option<usize>, f64),
        standing_key: u64,
        passed: &[(f64, i32)],
    ) -> (f64, f64) {
        *worked
            .entry(call_key(contract) << 56 | key(fit, count) << 40 | standing_key)
            .or_insert_with(|| self.gain_over_passing(contract, doubling, &self.game_chances(true, fit, count), passed))
    }

    /// The declaring side's count up to game of a contract in `strain`, ours
    /// if `ours`, by `mine` and `partner`, with the part `without` left out.
    /// Partner as told is counted by the count for people, which has no
    /// parts to leave out.
    fn counted(&self, mine: &HandValuation, partner: Opposite<'_>, strain: Option<Suit>, ours: bool, without: Option<Part>) -> f64 {
        self.counted_by(false, mine, partner, strain, ours, without)
    }

    /// [`Situation::counted`] by the count for slams.
    fn slam_counted(&self, mine: &HandValuation, partner: Opposite<'_>, strain: Option<Suit>, ours: bool, without: Option<Part>) -> f64 {
        self.counted_by(true, mine, partner, strain, ours, without)
    }

    /// The count of [`Situation::counted`], for slams if `slam`.
    fn counted_by(&self, slam: bool, mine: &HandValuation, partner: Opposite<'_>, strain: Option<Suit>, ours: bool, without: Option<Part>) -> f64 {
        match partner {
            Opposite::Dealt(partner) => count_by(if slam { &SLAM_WEIGHTS } else { &WEIGHTS }, mine, partner, &self.shown[1].1, strain, ours, without),
            Opposite::Told(told) => people_count(mine, told, strain, ours, slam),
        }
    }

    /// The contract that passing leaves, as `mine` and `partner` count it:
    /// its declarer's trumps, the count up to game, and for a contract above
    /// game ([`beyond_count`]) the count for slams.
    fn standing_counts(&self, mine: &HandValuation, partner: Opposite<'_>, without: Option<Part>) -> (Option<usize>, f64, Option<f64>) {
        let (strain, ours) = (trump(self.standing), self.ours);
        let slam = beyond_count(self.standing).then(|| self.slam_counted(mine, partner, strain, ours, without));
        (partner.fit(mine, strain, ours), self.counted(mine, partner, strain, ours, without), slam)
    }

    /// The quick losers that count against the contract that passing leaves:
    /// those of partner's contract above game, and otherwise none.
    fn standing_losers(&self, mine: &HandValuation) -> usize {
        if self.ours && beyond_count(self.standing) { self.quick_losers(mine, trump(self.standing)) } else { 0 }
    }

    /// Our side's scores of the contract that passing leaves, with their
    /// chances, from the chances that its declarer takes at least each number
    /// of tricks from none.
    fn standing_outcomes(&self, doubling: bool, at_least: &[f64]) -> Outcomes {
        let (standing, times) = (self.standing, self.times);
        let (level, strain) = (standing.level().unwrap(), trump(standing));
        match (self.ours, times) {
            (false, _) => passed_outcomes(standing, times, at_least),
            (true, 1) => competing_outcomes(standing, doubling, at_least),
            (true, _) => outcomes(at_least, |tricks| score_times(level, strain, times, tricks)),
        }
    }

    /// The chance that our `contract` makes and the IMPs that it is expected
    /// to gain over passing, from the chances that we take at least each
    /// number of tricks in it, `chances`, against `passed`, the outcomes of
    /// passing that have a chance.  In the strain of partner's contract, the
    /// two take the same tricks, so passing is scored on `chances` instead.
    fn gain_over_passing(&self, contract: Bid, doubling: bool, chances: &[f64], passed: &[(f64, i32)]) -> (f64, f64) {
        let bid = competing_outcomes(contract, doubling, chances);
        let gain = if self.ours && trump(contract) == trump(self.standing) {
            same_tricks(&bid, &self.standing_outcomes(doubling, chances))
        } else {
            bid.iter().filter(|&&(p, _)| p > 0.0).flat_map(|&(p, bid)| passed.iter().map(move |&(q, passed)| p * q * f64::from(imps(bid - passed)))).sum()
        };
        (made(&bid, contract), gain)
    }

    /// The fewest tricks that the opponents can cash at once against `mine`
    /// and any hand of partner's within what the calls have shown, in
    /// `strain`.
    fn quick_losers(&self, mine: &HandValuation, strain: Option<Suit>) -> usize {
        let (min, max) = &self.shown[1];
        fewest_quick_losers(mine, min, max, strain).unwrap_or(0)
    }

    /// The slams that the judgement weighs for a hand of values `mine`
    /// against `partners`, scored like the other calls of [`Situation::weigh_over`]
    /// (before [`against_passing`]).  Only those that it expects to make at
    /// least [`SLAM_HOPE`] of the time, and with no more quick losers than
    /// they can spare.
    ///
    /// A slam is worth what it gains over the contract below it in its
    /// strain, since the two take the same tricks: a grand slam over the
    /// small one, and a small slam over the game, which itself is weighed
    /// against passing as any game is.  Where that contract cannot be bid,
    /// the slam is weighed against passing.  (Weighing each slam against
    /// passing alone would let the IMPs scale make a slam over a part-score
    /// look hardly better than the game, however likely.)
    fn weigh_slams(&self, mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let slam_calls = || self.calls.iter().copied().filter(|&call| is_slam(call) && self.long_enough(mine, call));
        let mut weighed = Vec::new();
        if slam_calls().next().is_none() {
            return weighed;
        }
        let share = 1.0 / partners.len() as f64;
        let partner_hcp: f64 = share * partners.iter().map(|p| p.points()).sum::<f64>();
        // Even a void in every suit that partner has shown short adds no more
        // than this to partner's points, trumps and the seat's own count.
        let void = f64::from(short_halves(13, 0)) * WEIGHTS[0][Part::PartnerShort as usize];
        let most_shown_short = void * Suit::ALL.into_iter().filter(|&suit| self.shown[1].1.length[suit] <= 1).count() as f64;
        let (standing, doubling) = (self.standing, self.opponents_have_shown_strength());
        let standing_losers = self.standing_losers(mine);
        for strain in STRAINS {
            let mut slams: Vec<Weighed> = slam_calls().filter(|&call| trump(call) == strain).map(|call| Weighed::new(call, call)).collect();
            if slams.is_empty() {
                continue;
            }
            let trumps = strain.map_or(0.0, |suit| share * partners.iter().map(|p| (p.length(suit) - 3.0).max(0.0)).sum::<f64>());
            if own_count(mine, strain) + partner_hcp + trumps + most_shown_short < SLAM_COUNT {
                continue;
            }
            let losers = self.quick_losers(mine, strain);
            slams.retain(|w| !too_many_losers(w.call.level().unwrap() + 6, losers));
            if slams.is_empty() {
                continue;
            }
            // The count for slams alone says no less than what is weighed
            // below, so a slam that it gives too little chance is left out
            // before its outcomes are scored.
            let counts: Vec<(Option<usize>, f64)> = partners
                .iter()
                .map(|&partner| (partner.fit(mine, strain, true), self.slam_counted(mine, partner, strain, true, without)))
                .collect();
            slams.retain(|w| {
                let tricks = w.call.level().unwrap() + 6;
                let chance = |&(fit, count): &(Option<usize>, f64)| self.slam_chance(true, fit, tricks, count);
                share * counts.iter().map(chance).sum::<f64>() >= SLAM_HOPE
            });
            if slams.is_empty() {
                continue;
            }
            slams.sort_by_key(|w| w.call);
            for (&partner, &(our_fit, slam)) in partners.iter().zip(&counts) {
                let count = self.counted(mine, partner, strain, true, without);
                let chances = self.trick_chances(true, our_fit, count, slam, losers);
                let (standing_key, _, (_, passed)) = self.passed_with(&mut worked.passed, mine, partner, without, standing_losers, doubling);
                // What the contract below the slams in this strain gains over
                // passing, and its outcomes; each slam gains over the one
                // below it.  Where the game cannot be bid, the first slam is
                // weighed against passing.
                let game = game_in(strain);
                let (mut gain, mut below) = if game > standing {
                    let gain = self.gain_with(&mut worked.gains, game, doubling, (our_fit, count), standing_key, passed).1;
                    (gain, Some(competing_outcomes(game, doubling, &chances)))
                } else {
                    (0.0, None)
                };
                for w in &mut slams {
                    let bid = competing_outcomes(w.call, doubling, &chances);
                    gain += match &below {
                        Some(below) => same_tricks(&bid, below),
                        None => self.gain_over_passing(w.call, doubling, &chances, passed).1,
                    };
                    let chance = made(&bid, w.call);
                    w.add(share, chance, gain - self.caution * (1.0 - chance), slam);
                    below = Some(bid);
                }
            }
            weighed.extend(slams.into_iter().filter(|w| w.chance >= SLAM_HOPE));
        }
        weighed
    }

    /// [`Situation::weigh`] in response to partner's judged bid, the
    /// contract that passing leaves: for each of `partners`, the bidder's
    /// hands that the seat may face ([`Situation::partners`]), our side's
    /// tricks in its strain are spread as the seat's own count with that
    /// hand opposite, and the fit, give them, and each raise is scored against
    /// passing on the same tricks, with a game that fails doubled once the
    /// opponents have shown strength, as against them.
    fn weigh_raises(&self, mine: &HandValuation, partners: &[Opposite<'_>]) -> Vec<Weighed> {
        let standing = self.standing;
        let strain = trump(standing);
        let mut pass = Weighed::new(Bid::Pass, standing);
        let mut bids: Vec<Weighed> = self
            .calls
            .iter()
            .filter(|&&call| call != Bid::Pass && call != Bid::Double && !is_slam(call) && trump(call) == strain)
            .map(|&call| Weighed::new(call, call))
            .collect();
        let share = 1.0 / partners.len() as f64;
        let doubling = self.opponents_have_shown_strength();
        for &bidder in partners {
            let count = self.counted(mine, bidder, strain, true, None);
            let chances = self.game_chances(true, bidder.fit(mine, strain, true), count);
            let passed = competing_outcomes(standing, doubling, &chances);
            let stands = made(&passed, standing);
            pass.add(share, stands, -self.caution * (1.0 - stands), count);
            for w in &mut bids {
                let raised = competing_outcomes(w.call, doubling, &chances);
                let gain = same_tricks(&raised, &passed);
                let chance = made(&raised, w.call);
                w.add(share, chance, gain - self.caution * (1.0 - chance), count);
            }
        }
        bids.extend(self.weigh_slams(mine, partners, None, &mut Worked::default()).into_iter().filter(|w| trump(w.call) == strain));
        against_passing(std::iter::once(pass).chain(bids).collect())
    }

    /// Partner's bid that the seat responds to, if it does.
    pub(crate) fn responding_to(&self) -> Option<Bid> {
        matches!(self.kind, Kind::Respond { .. }).then_some(self.standing)
    }

    /// Whether partner's bid forces the seat to bid.
    #[cfg(any(test, feature = "benchmarks"))]
    pub(crate) fn is_forced(&self) -> bool {
        self.forced
    }

    /// Whether the contract that passing leaves is partner's.
    pub(crate) fn standing_is_ours(&self) -> bool {
        self.ours
    }

    /// The auction as anybody can deal it, knowing only what the calls have
    /// shown, dealt once from a seed of the auction: [`SEATS`] deals of all
    /// four hands or a few more, each fitting what its calls have shown
    /// ([`deal`]), of which it keeps the seat's hand, and partner's in the
    /// first [`DEALT`].  If none fits, the hands fit partner's calls alone,
    /// or if that cannot be done, are random.
    fn public(&self) -> &Public {
        self.public.get_or_init(|| self.deal_public(&self.shown[3]))
    }

    /// [`Situation::public`], with the seat's own hand fitting `own` in
    /// place of what its calls have shown.
    fn deal_public(&self, own: &(HandValuation, HandValuation)) -> Public {
        {
            let [left, partner, right, _] = &self.shown;
            let any = (HandValuation::MIN, HandValuation::MAX);
            let mut cards: Vec<Card> = Cards::ALL.into_iter().collect();
            let mut hasher = std::hash::DefaultHasher::new();
            self.seed.hash(&mut hasher);
            let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
            let (mut partners, mut seats, mut tried) = (Deals::default(), Vec::with_capacity(SEATS), 0);
            // Where the judgement weighs a penalty double, partner's hands are
            // those dealt with opponents' hands that make their judged bids,
            // if any are.
            let (mut keep, mut kept) = (self.against_keep(), Deals::default());
            for (tier, bounds) in [[partner, right, left, own], [partner, &any, &any, &any], [&any; 4]].into_iter().enumerate() {
                if partners.is_empty() {
                    (partners.fitted, kept.fitted) = (tier == 0, tier == 0);
                    tried = deal(&mut cards, &bounds, SHUFFLES, &mut rng, |hands| {
                        let opponents = [hands[1], hands[2]];
                        if partners.len() < DEALT {
                            partners.partners.push(hands[0]);
                            partners.opponents.push(opponents);
                        }
                        if let Some(keep) = &mut keep {
                            if kept.len() < DEALT && kept.fitted && keep(&hands[0], &opponents) {
                                kept.partners.push(hands[0]);
                                kept.opponents.push(opponents);
                            }
                        }
                        seats.push(hands[3]);
                        seats.len() < SEATS
                    });
                }
            }
            if !kept.is_empty() {
                partners = kept;
            }
            let fraction = seats.len() as f64 / tried as f64;
            Public { partners, seats, fraction }
        }
    }

    /// The values of [`DEALT`] of partner's hands when the seat holds
    /// `held`, remembered: the cards that it does not hold are dealt to the
    /// other three hands at random, from a seed of the auction and the hand,
    /// and the deal is kept if each fits what its calls have shown
    /// ([`deal_three`]), so that partner's hands never hold the seat's cards.
    /// After [`DEALT`] × [`ATTEMPTS`] tries it keeps however many fit; if none
    /// do, the calls are as good as impossible with the seat's hand, and
    /// partner's hands are dealt to fit partner's calls alone, or if that
    /// cannot be done either, at random.
    ///
    /// In response to partner's judged bid, only those of these hands with
    /// which the judgement makes that bid ([`Situation::choose`]) are kept,
    /// dealing more while they are fewer than [`ENOUGH`], or all that were
    /// dealt first if none is found.  A bid that the judgement makes with
    /// none of the hands in the auction's deals ([`Situation::band`]) shows
    /// only its length, so all the hands dealt stand for it.
    fn partners(&self, held: Cards) -> Arc<Deals> {
        if let Some(partners) = self.dealt.lock().unwrap().get(&held) {
            return partners.clone();
        }
        let [left, partner, right, _] = &self.shown;
        let any = (HandValuation::MIN, HandValuation::MAX);
        let mut hasher = std::hash::DefaultHasher::new();
        (self.seed, held).hash(&mut hasher);
        let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
        let mut cards: Vec<Card> = (Cards::ALL - held).into_iter().collect();
        let mut deal = |bounds| Deals::from_three(deal_three(&mut cards, bounds, DEALT, DEALT * ATTEMPTS, &mut rng));
        let (mut bounds, mut deals) = ([partner, right, left], Deals::default());
        for (tier, looser) in [bounds, [partner, &any, &any], [&any; 3]].into_iter().enumerate() {
            if deals.is_empty() {
                (bounds, deals) = (looser, deal(looser));
                deals.fitted = tier == 0;
            }
        }
        if let Some(mut keep) = self.keep() {
            let mut kept = deals.kept(&mut keep);
            for _ in 1..DEALINGS {
                if kept.len() >= ENOUGH {
                    break;
                }
                kept.extend(deal(bounds).kept(&mut keep));
            }
            if !kept.is_empty() {
                deals = kept;
            }
        }
        let deals = Arc::new(deals);
        let mut remembered = self.dealt.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert(held, deals.clone());
        deals
    }

    /// Which deals [`Situation::partners`] keeps, if not all: in response to
    /// partner's judged bid that shows a band, those in which partner's hand
    /// makes it, and where the judgement weighs a penalty double, those in
    /// which the opponents' hands make their last bids of the judgement's
    /// ([`Situation::against_keep`]).
    fn keep(&self) -> Option<Keep<'_>> {
        match &self.kind {
            Kind::Respond { bidder } if bidder.band(self.standing).is_some() => {
                let (call, mut worked) = (self.standing, Worked::default());
                Some(Box::new(move |partner, _| bidder.makes(partner, call, &mut worked)))
            }
            _ => self.against_keep(),
        }
    }

    /// Where the judgement weighs a penalty double, the deals in which each
    /// opponent's hand would have made its last bid ([`Against`]): a bid of
    /// the judgement's that some hand in its auction's deals makes, or a
    /// placement of the rules.
    fn against_keep(&self) -> Option<Keep<'_>> {
        let against = self.against.as_ref()?;
        let makers: Vec<(usize, &Maker)> = against
            .made
            .iter()
            .enumerate()
            .filter_map(|(k, made)| made.as_ref().map(|m| (k, m)))
            .filter(|(_, made)| match made {
                Maker::Judged(call, situation) => !situation.making_hands(*call, false).is_empty(),
                Maker::Placed(..) => true,
            })
            .collect();
        if makers.is_empty() {
            return None;
        }
        let mut worked: Vec<Worked> = makers.iter().map(|_| Worked::default()).collect();
        Some(Box::new(move |_, opponents| {
            makers.iter().zip(&mut worked).all(|(&(k, made), worked)| match made {
                Maker::Judged(call, situation) => situation.makes(&opponents[k], *call, worked),
                Maker::Placed(min, max) => opponents[k].within(*min, *max),
            })
        }))
    }

    /// Whether the judgement makes `call` here with a hand of values `hand`,
    /// weighed in the auction's deals, as the other seats read it.
    fn makes(&self, hand: &HandValuation, call: Bid, worked: &mut Worked) -> bool {
        let weighed = self.weigh_in_auction(self.public(), hand, worked);
        self.with_last_resort(&weighed, |c| self.shows(c, hand)) == call
    }

    /// [`Situation::weigh_over`] partner's hands in the auction's deals
    /// ([`Situation::public`]), or partner as the calls have told it, for a
    /// hand of `values`.
    fn weigh_in_auction(&self, public: &Public, values: &HandValuation, worked: &mut Worked) -> Vec<Weighed> {
        let weigh = |partners: &[Opposite<'_>], opponents, worked: &mut Worked| match &self.kind {
            Kind::Compete => self.weigh_over(values, partners, opponents, None, worked),
            Kind::Respond { .. } => self.weigh_raises(values, partners),
        };
        if self.told {
            let told = Told::new(&self.shown, &self.judged, values);
            return weigh(&[Opposite::Told(&told)], None, worked);
        }
        let partners: Vec<Opposite> = public.partners.iter().map(Opposite::Dealt).collect();
        weigh(&partners, public.partners.for_doubling(), worked)
    }

    /// The call that the judgement, weighing against partner's hands in the
    /// auction's deals, makes with each of the seat's hands in them
    /// ([`Situation::public`]), worked out for them all the first time it is
    /// asked for.
    ///
    /// Those partner's hands come from other deals, so they may hold cards of
    /// the hand weighed against them, as those that the seat's own hand is
    /// weighed against cannot ([`Situation::partners`]).  Dealing partner's
    /// hands for each from the cards that it does not hold is not worth its
    /// cost.  About 12% of the hands make another call than against 200 dealt
    /// so (3% differ between two such samples), but weighing against 20 of
    /// them gained +0.002 IMPs a deal (standard error 0.004) over 10,000 test
    /// deals, and readings took six times as long.  Commit e774785 has the
    /// code that measured it.
    fn chosen(&self) -> &[Bid] {
        self.chosen.get_or_init(|| self.chosen_in(self.public()))
    }

    /// The call that the judgement makes with each of the seat's hands in
    /// the deals `public`.
    fn chosen_in(&self, public: &Public) -> Vec<Bid> {
        let mut worked = Worked::default();
        public.seats.iter().map(|seat| self.with_last_resort(&self.weigh_in_auction(public, seat, &mut worked), |_| true)).collect()
    }

    /// The seat's hands with which the judgement makes `call`, in the
    /// auction's deals, and if `beyond`, for a game, those that go past it to
    /// a slam in its strain too.  Where there are none, the call is a rare
    /// one: the deals are made again with the seat's hand holding the length
    /// that the call shows ([`Situation::length_bounds`]), so that they have
    /// more such hands.  If there are still none, an earlier call of the
    /// seat's may have been a lie, and the judgement trusts its bid most: the
    /// deals are made again without the oldest of those calls, and the next
    /// oldest, until some hand makes it.  There may still be none.
    fn making_hands(&self, call: Bid, beyond: bool) -> Arc<Vec<HandValuation>> {
        if let Some((_, _, hands)) = self.made_by.lock().unwrap().iter().find(|(c, b, _)| *c == call && *b == beyond) {
            return hands.clone();
        }
        let makes = |c: Bid| c == call || (beyond && is_game(call) && is_slam(c) && trump(c) == trump(call));
        let pick = |public: &Public, chosen: &[Bid]| -> Vec<HandValuation> { public.seats.iter().zip(chosen).filter(|&(_, &c)| makes(c)).map(|(seat, _)| *seat).collect() };
        let mut hands = pick(self.public(), self.chosen());
        let (length, _) = self.length_bounds(call);
        for dropped in 0..=self.own_calls.len() {
            if !hands.is_empty() {
                break;
            }
            let (least, most) = self.own_calls[dropped..].iter().fold((HandValuation::MIN, HandValuation::MAX), |(least, most), (min, max)| (least.max(*min), most.min(*max)));
            let public = self.deal_public(&(least.max(length), most));
            hands = pick(&public, &self.chosen_in(&public));
        }
        let hands = Arc::new(hands);
        self.made_by.lock().unwrap().push((call, beyond, hands.clone()));
        hands
    }

    /// The seat's hands in the auction's deals with which the judgement
    /// makes `call` ([`Situation::chosen`]).
    #[cfg(test)]
    fn making(&self, call: Bid) -> impl Iterator<Item = &HandValuation> {
        self.public().seats.iter().zip(self.chosen()).filter(move |&(_, &c)| c == call).map(|(seat, _)| seat)
    }

    /// The IMPs charged against a contract of ours that goes down.
    pub(crate) fn caution(&self) -> f64 {
        self.caution
    }

    /// Whether `hand` is one that the table's bid `call` shows, in each of
    /// the counts that it bounds ([`Situation::band_bounds`]), which any hand
    /// is when it shows no range.
    fn shows(&self, call: Bid, hand: &HandValuation) -> bool {
        self.band_bounds(call).is_none_or(|(min, max)| {
            let counts = |h: &HandValuation| shown_counts(h, trump(call));
            counts(hand).iter().zip(counts(&min)).zip(counts(&max)).all(|((&c, least), most)| (least..=most).contains(&c))
        })
    }

    /// The fewest and the most high-card points of the hands with which the
    /// judgement makes `call` ([`Situation::band_bounds`]), if it shows any.
    fn band(&self, call: Bid) -> Option<(u8, u8)> {
        self.band_bounds(call).map(|(min, max)| (min.hcp, max.hcp))
    }

    /// The fewest and the most of each point count that the hands have with
    /// which the judgement makes `call`, a bid against the opponents, in the
    /// auction's deals, if it is one of the bids weighed and there are any
    /// ([`shown_counts`]: the high-card points, with the long cards, and the
    /// suit high card points of the bid suit as trumps, where it bids a suit;
    /// `shcp2`, which counts the longest suit, is only for showing a hand
    /// before its trumps are known).  Where the
    /// judgement may not pass, a game has no most; and over partner's
    /// forcing bid, of the bids below game, the last resort, that of the
    /// weakest hands in the deals has no least, and that of the strongest no
    /// most.  A pass shows nothing, and a slam, which places the contract,
    /// only its length, so they are answered without working out the deals.
    fn band_bounds(&self, call: Bid) -> Option<(HandValuation, HandValuation)> {
        if call == Bid::Pass || is_slam(call) || !self.calls.contains(&call) {
            return None;
        }
        let suit = trump(call);
        // The hands that go past a game to a slam in its strain would have
        // bid the game too, so they take nothing from what it shows.
        let made = self.making_hands(call, false);
        let beyond = self.making_hands(call, true);
        let mut least = shown_counts(made.first()?, suit);
        let mut most = shown_counts(beyond.first()?, suit);
        for hand in made.iter() {
            let counts = shown_counts(hand, suit);
            least = std::array::from_fn(|k| least[k].min(counts[k]));
        }
        for hand in beyond.iter() {
            let counts = shown_counts(hand, suit);
            most = std::array::from_fn(|k| most[k].max(counts[k]));
        }
        let (any_least, any_most) = (shown_counts(&HandValuation::MIN, suit), shown_counts(&HandValuation::MAX, suit));
        if self.forced && !is_game(call) {
            // Every hand that comes to the last resort makes one of them, so
            // a hand weaker or stronger than any in the deals makes the bid
            // of the weakest or the strongest of them.
            let seats: Vec<[u8; 3]> = self.public().seats.iter().map(|seat| shown_counts(seat, suit)).collect();
            for k in 0..3 {
                if seats.iter().all(|seat| seat[k] >= least[k]) {
                    least[k] = any_least[k];
                }
                if seats.iter().all(|seat| seat[k] <= most[k]) {
                    most[k] = any_most[k];
                }
            }
        } else if (!self.passable && is_game(call)) || call == Bid::Double {
            // A game that it bids with some hands it bids with any stronger
            // one too, and so a penalty double, since the more points we
            // hold, the fewer they have and the likelier their contract
            // fails.  (Their calls have shown strength, and the hands in the
            // deals that fit them are held to what is left.)
            most = any_most;
        }
        let tracked = tracked_counts();
        for k in 0..3 {
            if !tracked[k] {
                (least[k], most[k]) = (any_least[k], any_most[k]);
            }
        }
        let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
        set_shown_counts(&mut min, suit, least);
        set_shown_counts(&mut max, suit, most);
        Some((min, max))
    }

    /// The count for people of our `call` with `hand`, opposite partner as
    /// the calls have told it ([`Told`]): its parts, the call's
    /// threshold, and the chance that it makes ([`people_chance`]).  `None`
    /// for a pass, or a call that the count has no threshold for.
    pub(crate) fn counted_as_told(&self, hand: &HandValuation, call: Bid) -> Option<(PeopleParts, f64, f64)> {
        let tricks = call.level()? + 6;
        let strain = trump(call);
        let told = Told::new(&self.shown, &self.judged, hand);
        let fit = told.fit(hand, strain, true);
        let parts = people_parts(hand, &told, strain, is_slam(call));
        let (threshold, _) = people_threshold(true, fit, tricks)?;
        let chance = people_chance(true, fit, tricks, parts.total())?;
        Some((parts, threshold, chance))
    }

    /// The probable range of the high-card points of the hands with which
    /// the judgement makes `call`: their mean less and plus their standard
    /// deviation, each to the nearest point, within [`Situation::band`],
    /// for a call that shows a band.  For a game, the hands that go past it
    /// to a slam in its strain count too, as they would have bid the game.
    /// It is about the middle two thirds of the hands, some 3½ points wide
    /// where the band is 7½ (`robot/slam-model.md`).  The band stays the
    /// bound that the judgement keeps to and that hands are dealt by; the
    /// probable range is what told partner and people read the bid as.
    fn probable(&self, call: Bid) -> Option<(u8, u8)> {
        let (least, most) = self.band(call)?;
        let (mean, sd) = self.points_of(call);
        let point = |x: f64| (x.round().clamp(0.0, 40.0) as u8).clamp(least, most);
        Some((point(mean - sd), point(mean + sd)))
    }

    /// The mean and the standard deviation of the high-card points of the
    /// hands with which the judgement makes `call` in the auction's deals,
    /// for a call that shows a band ([`Situation::band`]); for a game, with
    /// the hands that go past it to a slam in its strain.
    pub(crate) fn points(&self, call: Bid) -> Option<(f64, f64)> {
        self.band(call)?;
        Some(self.points_of(call))
    }

    /// [`Situation::points`] of a call that shows a band.
    fn points_of(&self, call: Bid) -> (f64, f64) {
        let (n, sum, squares) = self.making_hands(call, true).iter().fold((0.0, 0.0, 0.0), |(n, sum, squares), seat| {
            let hcp = f64::from(seat.hcp);
            (n + 1.0, sum + hcp, squares + hcp * hcp)
        });
        let mean = sum / n;
        (mean, (squares / n - mean * mean).max(0.0).sqrt())
    }

    /// What a call of `call` probably shows: [`Situation::bounds`], but with
    /// the probable range of the hands' high-card points
    /// ([`Situation::probable`]) in place of their band.
    pub(crate) fn probable_bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let (mut min, mut max) = self.length_bounds(call);
        if let Some((least, most)) = self.probable(call) {
            (min.hcp, max.hcp) = (least, most);
        }
        (min, max)
    }

    /// The call of the most expected IMPs of those `weighed` for a hand of
    /// `hcp` high-card points that are among those of the hands with which
    /// it makes the bid in the auction's deals ([`Situation::band`]): a bid
    /// means those hands, so the judgement makes it only with a hand that
    /// they describe.
    fn choose(&self, weighed: &[Weighed], hand: &HandValuation) -> Bid {
        self.decide(weighed, |call| self.shows(call, hand))
    }

    /// The call of the most expected IMPs of those `weighed` that are
    /// `allowed`; but when that is a pass that the judgement may not make,
    /// the game or slam of the most that makes more often than not, if there
    /// is one, and otherwise a pass, which leaves the call to the table.
    /// Over partner's forcing bid, it chooses only whether to bid one of
    /// those: its other bids are the table's last resort
    /// ([`Situation::forced_bid`]).
    fn decide(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Bid {
        let places = |call: Bid| is_game(call) || is_slam(call);
        let mut weighed: Vec<&Weighed> = weighed.iter().filter(|w| !self.forced || w.call == Bid::Pass || places(w.call)).collect();
        weighed.sort_by(|a, b| b.score.total_cmp(&a.score));
        // Whether a call is allowed is asked only as far as needed, as
        // [`Situation::band`] works out the auction's deals.
        match weighed.iter().find(|w| allowed(w.call)) {
            Some(w) if w.call != Bid::Pass || self.passable => w.call,
            _ => weighed.iter().find(|w| places(w.call) && w.chance > 0.5 && allowed(w.call)).map_or(Bid::Pass, |w| w.call),
        }
    }

    /// [`Situation::decide`], but where partner's bid forces and that is a
    /// pass, the last resort ([`Situation::last_resort`]): the call that a
    /// hand makes when nothing else in the table fits it, so that a bid
    /// shows those hands too.
    fn with_last_resort(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Bid {
        match self.decide(weighed, &allowed) {
            Bid::Pass if self.forced => self.last_resort(weighed, allowed).unwrap_or(Bid::Pass),
            call => call,
        }
    }

    /// The bid of the most expected IMPs of those `weighed` below game, or
    /// if it weighs none, of the games, which it has already chosen not to
    /// bid ([`Situation::decide`]); of the `allowed` ones if any is, or
    /// `None` if it weighs no bid.
    fn last_resort(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Option<Bid> {
        let bids = || weighed.iter().filter(|w| w.call != Bid::Pass && w.call != Bid::Double && !is_slam(w.call));
        let mut bids: Vec<&Weighed> = if bids().any(|w| !is_game(w.call)) { bids().filter(|w| !is_game(w.call)).collect() } else { bids().collect() };
        bids.sort_by(|a, b| b.score.total_cmp(&a.score));
        bids.iter().find(|w| allowed(w.call)).or(bids.first()).map(|w| w.call)
    }

    /// Over partner's forcing bid, the bid that the judgement makes with
    /// `hand` when nothing in the table fits, so as not to pass: the best of
    /// all the bids that it weighs, keeping to what they show
    /// ([`Situation::band`]) if any does.  `None` where partner's bid does
    /// not force, or the judgement weighs no bid.
    pub(crate) fn forced_bid(&self, hand: &Hand) -> Option<Bid> {
        if !self.forced {
            return None;
        }
        self.last_resort(&self.weigh(hand), |call| self.shows(call, &hand.values))
    }

    /// The call that the judgement makes with `hand`.
    pub(crate) fn best(&self, hand: &Hand) -> Bid {
        if let Some(&best) = self.best.lock().unwrap().get(&hand.cards) {
            return best;
        }
        // An invitation is answered by the rule that it was made under.
        let best = match self.invited() {
            Some(i) if i.accepts(hand) && self.calls.contains(&i.game) => i.game,
            Some(_) => Bid::Pass,
            None => self.choose(&self.weigh(hand), &hand.values),
        };
        let mut remembered = self.best.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert(hand.cards, best);
        best
    }

    /// The parts of the count that made the judgement's `chosen` call with
    /// `hand`: those without which it would make another call, with that
    /// call.
    pub(crate) fn deciding(&self, hand: &Hand, chosen: Bid) -> Vec<(Part, Bid)> {
        // The count for people has no parts to leave out.
        if matches!(self.kind, Kind::Respond { .. }) || self.told {
            return Vec::new();
        }
        let mut worked = Worked::default();
        self.with_partners(hand, |partners, opponents| {
            Part::ALL
                .into_iter()
                .filter_map(|part| {
                    let instead = self.choose(&self.weigh_over(hand, partners, opponents, Some(part), &mut worked), &hand.values);
                    (instead != chosen).then_some((part, instead))
                })
                .collect()
        })
    }

    /// The chances that the declaring side, with `fit` trumps, takes at least
    /// none to thirteen tricks and one more, when a contract beyond what the
    /// count up to game says ([`most_counted`]) is in question: those that it
    /// counts by it, from `count`, and above them by the count for slams, from
    /// `slam`; no chance of a slam that has fewer tricks to spare than the
    /// quick `losers`.
    fn trick_chances(&self, ours: bool, fit: Option<usize>, count: f64, slam: f64, losers: usize) -> Vec<f64> {
        let most = most_counted(fit.is_some());
        let mut least_so_far: f64 = 1.0;
        (0..=14)
            .map(|tricks| {
                let chance = match tricks {
                    0 => 1.0,
                    14 => 0.0,
                    t if too_many_losers(t, losers) => 0.0,
                    t if t <= most => self.game_chance(ours, fit, t, count).unwrap_or(0.0),
                    t => self.slam_chance(ours, fit, t, slam),
                };
                // The two counts need not agree, but no more tricks are likelier
                // than fewer.
                least_so_far = least_so_far.min(chance);
                least_so_far
            })
            .collect()
    }

    /// The chances of the tricks of the contract that passing leaves, from what
    /// [`Situation::standing_counts`] gives of it.
    fn standing_chances(&self, ours: bool, fit: Option<usize>, count: f64, slam: Option<f64>, losers: usize) -> Vec<f64> {
        match slam {
            Some(slam) => self.trick_chances(ours, fit, count, slam, losers),
            None => self.game_chances(ours, fit, count),
        }
    }

    /// [`at_least`] by the count up to game, `count`: the whole count's, or
    /// for partner told the count for people's.
    fn game_chances(&self, ours: bool, fit: Option<usize>, count: f64) -> Vec<f64> {
        at_least(fit, |t| self.game_chance(ours, fit, t, count))
    }

    /// The chance of `tricks` tricks by the count up to game, `count`: as the
    /// sheet gives it for the whole count, or for partner told by the lines of
    /// the count for people.
    fn game_chance(&self, ours: bool, fit: Option<usize>, tricks: usize, count: f64) -> Option<f64> {
        if self.told { people_chance(ours, fit, tricks, count) } else { chance_at(Counting::Whole, Play::Real, ours, fit, tricks, count) }
    }

    /// The chance of a slam of `tricks` tricks by the count for slams, `count`:
    /// the robot's, or for partner told the count for people's.
    fn slam_chance(&self, ours: bool, fit: Option<usize>, tricks: usize, count: f64) -> f64 {
        if self.told { people_chance(ours, fit, tricks, count) } else { slam_chance_at(Play::Real, ours, fit, tricks, count) }.unwrap_or(0.0)
    }

    /// Whether either opponent's calls have shown any strength: a least
    /// number of points of any count.  Only then does the judgement expect
    /// them to double a game of ours that fails.
    fn opponents_have_shown_strength(&self) -> bool {
        [&self.shown[0], &self.shown[2]].iter().any(|(min, _)| min.shows_points())
    }

    /// The fewest cards with which the judgement bids `suit`: six, or enough
    /// for eight with partner's fewest.
    fn shortest(&self, suit: Suit) -> u8 {
        6u8.min(8u8.saturating_sub(self.shown[1].0.length[suit]))
    }

    /// What a call of `call` shows, as bounds: a bid against the opponents
    /// shows its length ([`Situation::length_bounds`]) and the fewest to the
    /// most high-card points of the hands with which the judgement makes it
    /// in the auction's deals ([`Situation::band`]), which it keeps to
    /// ([`Situation::choose`]); a pass and a response show nothing.
    pub(crate) fn bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let (mut min, mut max) = self.length_bounds(call);
        if let Some((least, most)) = self.band_bounds(call) {
            let suit = trump(call);
            set_shown_counts(&mut min, suit, shown_counts(&least, suit));
            set_shown_counts(&mut max, suit, shown_counts(&most, suit));
        }
        (min, max)
    }

    /// What `call` shows by its length: a bid against the opponents in a
    /// suit, six cards or enough for eight with partner's fewest.
    fn length_bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let mut min = HandValuation::MIN;
        if let (Kind::Compete, Bid::Suit(_, suit)) = (&self.kind, call) {
            min.length[suit] = self.shortest(suit);
        }
        (min, HandValuation::MAX)
    }
}

/// `weighed`, passing first, with each score the IMPs over passing, which
/// carries the caution of a contract of partner's that it leaves.
fn against_passing(mut weighed: Vec<Weighed>) -> Vec<Weighed> {
    let pass = weighed[0].score;
    for w in &mut weighed {
        w.score -= pass;
    }
    weighed
}

/// The point counts that a judged bid shows, as the table reads them: the
/// high-card points, with the long cards ([`HandValuation::lhcp`]), and
/// the suit high card points of `suit` as trumps, if the call is in a suit
/// (otherwise none, as 0).  `shcp2`, the suit high card points of the
/// longest suit, is only for displaying a hand whose trumps are not yet
/// known.
fn shown_counts(hand: &HandValuation, suit: Option<Suit>) -> [u8; 3] {
    [hand.hcp, hand.lhcp, suit.map_or(0, |suit| hand.shcp_in[suit])]
}

/// Which of the [`shown_counts`] a judged bid bounds: only the high-card
/// points for now.  Bounding the others as well turns away hands that the
/// judgement would bid with (a 6-point hand with a five-card suit, outside
/// the long-card points of the hands in the deals), so that it passes where
/// the table says that only 0–5 points pass.  Tests may set `TRACK` to a
/// list of `hcp`, `lhcp` and `shcp` to try others.
fn tracked_counts() -> [bool; 3] {
    #[cfg(test)]
    if let Ok(tracked) = std::env::var("TRACK") {
        return ["hcp", "lhcp", "shcp"].map(|name| tracked.split(',').any(|t| t == name));
    }
    [true, false, false]
}

/// [`shown_counts`] set in the bounds `hand`.
fn set_shown_counts(hand: &mut HandValuation, suit: Option<Suit>, [hcp, lhcp, shcp]: [u8; 3]) {
    (hand.hcp, hand.lhcp) = (hcp, lhcp);
    if let Some(suit) = suit {
        hand.shcp_in[suit] = shcp;
    }
}

/// A call's place among all, as a number, for [`Worked`].
fn call_key(call: Bid) -> u64 {
    let level = call.level().expect("a bid") as u64;
    level * 8 + trump(call).map_or(4, |suit| suit as u64)
}

/// A contract's fit, none at notrump, and its count, as one number of 16
/// bits for [`Worked`].  The count is kept in eighths of a point, which holds
/// the halves that [`WEIGHTS`] counts in.
fn key(fit: Option<usize>, count: f64) -> u64 {
    let eighths = 8.0 * count;
    debug_assert_eq!(eighths, eighths.round(), "a count of {count} is not in eighths of a point");
    let eighths = (eighths.round() as i64 + 1024) as u64;
    debug_assert!(eighths < 1 << 12);
    (fit.map_or(15, |fit| fit as u64) << 12) | eighths
}

/// What [`Situation::weigh_over`] has worked out from counts and fits, by
/// their [`key`]s.
#[derive(Default)]
struct Worked {
    /// The chance that their contract makes and its outcomes that have a
    /// chance, by its key.
    passed: HashMap<u64, (f64, Outcomes), Mixed>,
    /// What a penalty double of their contract gives with the opponents'
    /// hands ([`Situation::doubled`]), by the key of their count.
    doubled: HashMap<u64, (f64, f64, f64), Mixed>,
    /// The chance that each of our calls makes and the IMPs it is expected
    /// to gain over passing, by the call's place among the calls, its key
    /// and that of their contract.
    gains: HashMap<u64, (f64, f64), Mixed>,
}

/// Hashes a key of [`Worked`], a number, by mixing its bits with a
/// multiplication or two, since the standard hash took most of the time.
type Mixed = std::hash::BuildHasherDefault<Mixer>;

/// The [`Hasher`] of [`Mixed`].
#[derive(Default)]
struct Mixer(u64);

impl Hasher for Mixer {
    fn finish(&self) -> u64 {
        self.0
    }
    fn write(&mut self, _: &[u8]) {
        unreachable!("only numbers are hashed")
    }
    fn write_u64(&mut self, n: u64) {
        // The finisher of SplitMix64, which spreads every bit over all.
        let n = (n ^ (n >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        let n = (n ^ (n >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        self.0 = n ^ (n >> 31);
    }
}

/// The declaring side's trumps in `strain` (none at notrump), ours if
/// `ours`, by `mine` and `partner`.
fn fit_of(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>, ours: bool) -> Option<usize> {
    strain.map(|suit| {
        let our = usize::from(mine.length[suit]) + usize::from(partner.length[suit]);
        if ours { our } else { 13usize.saturating_sub(our) }
    })
}

/// Partner, as the judgement weighs it: one of partner's hands dealt to fit
/// the calls, or partner as the calls have told it.
#[derive(Clone, Copy, Debug)]
enum Opposite<'a> {
    Dealt(&'a HandValuation),
    Told(&'a Told),
}

impl Opposite<'_> {
    /// The declaring side's trumps in `strain` (none at notrump), ours if
    /// `ours`, with the seat's hand `mine`.
    fn fit(self, mine: &HandValuation, strain: Option<Suit>, ours: bool) -> Option<usize> {
        match self {
            Opposite::Dealt(partner) => fit_of(mine, partner, strain, ours),
            Opposite::Told(told) => told.fit(mine, strain, ours),
        }
    }

    /// Partner's high-card points.
    fn points(self) -> f64 {
        match self {
            Opposite::Dealt(partner) => f64::from(partner.hcp),
            Opposite::Told(told) => told.points,
        }
    }

    /// Partner's cards in `suit`.
    fn length(self, suit: Suit) -> f64 {
        match self {
            Opposite::Dealt(partner) => f64::from(partner.length[suit]),
            Opposite::Told(told) => told.length[suit as usize],
        }
    }
}

/// The IMPs that a contract is expected to gain over another in its strain,
/// which takes the same tricks, from the outcomes of each.
fn same_tricks(bid: &[(f64, i32)], other: &[(f64, i32)]) -> f64 {
    bid.iter().zip(other).map(|(&(p, bid), &(_, other))| p * f64::from(imps(bid - other))).sum()
}

/// The chances that the declaring side, with `fit` trumps (none at
/// notrump), takes at least none to the most tricks and one more: 1 for none,
/// 0 above the most, and `chance` of each number between.
fn at_least(fit: Option<usize>, chance: impl Fn(usize) -> Option<f64>) -> Vec<f64> {
    let most = most_counted(fit.is_some());
    (0..=most + 1)
        .map(|tricks| match tricks {
            0 => 1.0,
            t if t > most => 0.0,
            t => chance(t).unwrap_or(0.0),
        })
        .collect()
}

/// The outcomes of a contract, each with its chance: our side's score.
type Outcomes = Vec<(f64, i32)>;

/// The outcomes of a contract, from the chances that the declaring side
/// takes at least each number of tricks from none, with our side's `score`
/// of each number of tricks.
fn outcomes(at_least: &[f64], score: impl Fn(usize) -> i32) -> Outcomes {
    at_least.windows(2).zip(0..).map(|(chances, tricks)| (chances[0] - chances[1], score(tricks))).collect()
}

/// Our side's scores of the opponents' `contract`, which passing leaves,
/// with their chances, from the chances that they take at least each number
/// of tricks from none: its overtricks do not count, since the opponents
/// would show the strength that takes them by bidding on, and the judgement
/// weighs again when they do.  It counts `times` over, as doubled or
/// redoubled.
fn passed_outcomes(contract: Bid, times: i32, at_least: &[f64]) -> Outcomes {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    outcomes(at_least, |tricks| -score_times(level, strain, times, tricks.min(level + 6)))
}

/// Our side's scores of our `contract`, with their chances, from the
/// chances that we take at least each number of tricks from none: doubled
/// when it fails, if it is a game and `doubling`, since opponents who have
/// shown strength double a game that they expect to beat, and a contract
/// below game is doubled for takeout.
fn competing_outcomes(contract: Bid, doubling: bool, at_least: &[f64]) -> Outcomes {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    let doubled = doubling && level + 6 >= game_tricks(strain);
    outcomes(at_least, |tricks| score(level, strain, doubled && tricks < level + 6, tricks))
}

/// The chance that `contract` makes, of `outcomes`.
fn made(outcomes: &[(f64, i32)], contract: Bid) -> f64 {
    let need = contract.level().unwrap() + 6;
    outcomes[need..].iter().map(|(p, _)| p).sum()
}

mod invites;
use invites::Invitation;

#[cfg(test)]
mod tests;
