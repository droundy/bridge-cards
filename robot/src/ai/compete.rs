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
//! that has more quick losers than it can spare against the hand dealt for
//! partner (against partner told, anything partner's calls allow), and each
//! is weighed against the contract below it in its strain
//! ([`Situation::weigh_slams`]).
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
use super::dealing::{deal, deal_three, deal_three_by_suits};
use super::knowledge::{imps, score, score_times};
use super::datagen::{game_in, STRAINS};
use super::points_formula::people::{people_chance, people_count, people_parts, people_threshold, PeopleParts, Told};
use super::points_formula::{chance_at, count_by, fewest_quick_losers, game_tricks, own_count, parts_by, quick_losers, short_halves, slam_chance_at, slam_threshold, threshold, Counting, Play, SLAM_WEIGHTS, WEIGHTS};
use super::sayc::is_major;
use super::{Convention, Forcing, Hand};
use asking::{may_ask, Ask, Asked, Trumps, ASK};
use crate::{bid_follows, Bid};
use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::SeedableRng;
use std::collections::HashMap;
use std::hash::{Hash, Hasher};
use std::sync::{Arc, Mutex, OnceLock};

/// The kinds of contract, from the smallest.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum ContractKind {
    PartScore,
    Game,
    SmallSlam,
    GrandSlam,
}

impl ContractKind {
    pub(crate) fn of(bid: Bid) -> Self {
        match bid {
            Bid::Suit(7, _) | Bid::NT(7) => ContractKind::GrandSlam,
            Bid::Suit(6, _) | Bid::NT(6) => ContractKind::SmallSlam,
            Bid::NT(level) if level >= 3 => ContractKind::Game,
            Bid::Suit(level, Suit::Hearts | Suit::Spades) if level >= 4 => ContractKind::Game,
            Bid::Suit(level, _) if level >= 5 => ContractKind::Game,
            _ => ContractKind::PartScore,
        }
    }
    pub(crate) fn name(self) -> &'static str {
        match self {
            ContractKind::PartScore => "part-score",
            ContractKind::Game => "game",
            ContractKind::SmallSlam => "small slam",
            ContractKind::GrandSlam => "grand slam",
        }
    }
}

/// The trump suit of a bid, which is `None` for notrump.
pub(crate) fn trump(bid: Bid) -> Option<Suit> {
    match bid {
        Bid::Suit(_, suit) => Some(suit),
        _ => None,
    }
}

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
    /// For a bid over their game or more, which scores the lesser of its
    /// gains with partner weak and with partner strong, each of those
    /// ([`Situation::weigh_over`]).
    pub(crate) ends: Option<[End; 2]>,
}

/// A bid over their game or more, weighed with the lower or the upper half
/// of partner's hands by high-card points ([`Situation::weigh_over`]).
#[derive(Clone, Copy, Debug)]
pub(crate) struct End {
    /// Partner's high-card points, the mean of the half.
    pub(crate) partner: f64,
    /// The chance that their contract makes, if we pass.
    pub(crate) theirs: f64,
    /// The IMPs that the bid gains over passing.
    pub(crate) score: f64,
    /// The tricks beyond the bid's contract, or short of it if negative,
    /// that we most likely take: those that we take at least half the
    /// time.  `None` for a slam, which is counted otherwise.
    pub(crate) made_by: Option<i64>,
}

impl Weighed {
    /// `call`, leaving `contract`, with nothing yet counted.
    fn new(call: Bid, contract: Bid) -> Weighed {
        Weighed { call, contract, chance: 0.0, score: 0.0, count: 0.0, ends: None }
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
    /// Whether partner's contract is a preempt, whose raise is to play and
    /// invites nothing ([`Convention::is_preempt`]).
    preempt: bool,
    /// Whether the contract that stands is the opponent's on the right, a
    /// bid that forces their partner to bid again, so that passing does not
    /// leave it, as with Michaels.
    forces_them: bool,
    /// How many IMPs a contract of ours that goes down counts against a
    /// call, as the table's `Judged` entry has it ([`CAUTION`]).
    caution: f64,
    /// How the seat counts its hand (`Convention::with_aggression`), which
    /// the judgement does itself: it starts from the cards.
    aggression: super::Aggression,
    /// Whether our side is vulnerable, which our contracts are scored by
    /// ([`Convention::vulnerable`]).
    we_are_vulnerable: bool,
    /// Whether the opponents are vulnerable, which theirs are scored by.
    they_are_vulnerable: bool,
    /// For a seat with an aggression, the situation as the system has it,
    /// which says what bids mean ([`Situation::as_read`]).
    system: Option<Arc<Situation>>,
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
    /// Partner's hands dealt from the cards that each hand asked about so
    /// far does not hold ([`Situation::partners`]).
    dealt: Mutex<HashMap<Cards, Arc<Vec<HandValuation>>>>,
    /// Whether each hand asked about so far would start a cue auction in
    /// each agreed suit ([`Situation::worth_cueing`]), which deals partner's
    /// hands again for the controls.
    cueing: Mutex<HashMap<(Cards, Suit), bool>>,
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
    /// The ask that the judgement weighs, if it may ask
    /// ([`asking::ask_after`], [`Situation::weigh_ask`]).
    ask: Option<Ask>,
    /// The side controls already established in a cue auction.
    cue: Option<super::cue::Exchange>,
    /// What the convention that a call is weighed by ([`Convention::Judged`])
    /// asks of the hand, for the calls whose convention asks anything.
    needs: Vec<(Bid, (HandValuation, HandValuation))>,
    /// Where it may ask, the bids in a suit or notrump up to game or of a
    /// slam that are not among its calls, as other entries of the table
    /// describe them, or in a cue auction the sign-off in game: it asks
    /// only if asking is better than these too, but never makes them
    /// itself.
    rivals: Vec<Bid>,
    kind: Kind,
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

/// How [`Situation::weigh_calls`] weighs its calls.
#[derive(Clone, Copy, Debug)]
enum Weighing {
    /// As the judgement's own calls: by their length, with invitations.
    Competing,
    /// As the contracts that the asker places after partner's answer, with
    /// the trump suit agreed and nothing invited; the slams that the
    /// judgement would not weigh are left out if `prune`.
    Placing { prune: bool },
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
    /// Partner has answered our ask with `step` ([`asking`]): the contract
    /// is placed by the situation in which we asked, `asked`, against the
    /// hands of partner's that it dealt that give that answer.
    Place { asked: Arc<Situation>, step: usize },
}

/// The hands that make a call: the call, whether it counts a game's hands
/// that go on to a slam, and the hands ([`Situation::making_hands`]).
type Made = (Bid, bool, Arc<Vec<HandValuation>>);

/// The deals of an auction as anybody can make them ([`Situation::public`]):
/// the values of partner's hand and of the seat's in each.
#[derive(Debug)]
struct Public {
    partners: Vec<HandValuation>,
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
    invites::goes_on_to(call)?;
    match table.refine(&history[..n - 1])? {
        Convention::Judging { situation, .. } if matches!(situation.kind, Kind::Compete) => Some((call, situation)),
        _ => None,
    }
}

/// How the judgement scores making the call of a convention that it owns
/// ([`Convention::Judged`]), and so where it weighs it ([`weighs`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Scored {
    /// As the contract that it leaves: a pass, or a natural bid in a suit or
    /// notrump up to game or of a slam, against passing.
    Contract,
    /// As the slam that it is, in a cue auction ([`super::cue::active`]),
    /// against signing off in game.
    AfterCues,
    /// As their contract doubled, by our defence ([`defence`]).
    PenaltyDouble,
    /// By the best contract to place after each of partner's answers
    /// ([`Situation::weigh_ask`]).
    Ask { bid: Bid, asked: Asked, trumps: Trumps },
}

/// A convention that the judgement owns: an entry as any of a table's, which
/// says in which auctions its call may be made and with what hands, and how
/// the judgement scores making it.
pub type Judgeable = (Scored, Convention);

/// The first of the judgement's conventions `options` that it weighs the
/// last of `bids` by, if any.
pub(crate) fn option<'a>(table: &Convention, options: &'a [Judgeable], bids: &[Bid]) -> Option<&'a Judgeable> {
    options.iter().find(|(scored, entry)| entry.matches(bids) && weighs(table, bids, *scored))
}

/// Whether the judgement weighs the last of `bids`, a legal call that the
/// auctions of one of its conventions match, as `scored` says.
///
/// As a contract, it weighs a call after an
/// auction that it weighs ([`standing`]), except the pass that would end the
/// auction with the opponents' contract ([`passes_out`]) and a pass of
/// partner's bid when it forces ([`forced`]); and in response to partner's
/// judged bid, only passing and raising it in its strain.  It still weighs
/// its bids against passing where it may not pass, and when it would rather
/// pass, it bids only a game or a slam that makes more often than not, and
/// otherwise leaves the call to the table's other entries
/// ([`Situation::decide`]); but over partner's forcing bid, when none of
/// those fits, it makes the best of its bids ([`Situation::forced_bid`]).
/// The call that asks is no contract, and in a cue auction only the slam and
/// the ask are weighed.
fn weighs(table: &Convention, bids: &[Bid], scored: Scored) -> bool {
    let Some((&call, history)) = bids.split_last() else { return false };
    if !bid_follows(history, call) {
        return false;
    }
    // After our ask: partner answers in a step, the asker places the
    // contract, and partner passes it.
    let in_ask = if let Some(ask) = answering(table, history) {
        Some(ask.step_of(call).is_some())
    } else if let Some((asked, step)) = placing(table, history) {
        let ask = asked.ask.expect("a situation that asked");
        Some(ask.continues(step, if call == Bid::Pass { history[history.len() - 2] } else { call }))
    } else {
        captained(table, history).then_some(call == Bid::Pass)
    };
    if let Some(weighed) = in_ask {
        return weighed && scored == Scored::Contract;
    }
    let cued = super::cue::active(table, history).is_some();
    let ask = if may_ask(bids) { asking::ask_after(table, history).filter(|ask| ask.bid == call) } else { None };
    let standing = standing(history);
    match scored {
        Scored::Ask { bid, asked, trumps } => {
            ask.is_some()
                && ask == trumps.ask(asked, bid, table, history)
                && !table.judgement().1
                && (cued || (standing.is_some_and(|s| s.bid < call) && responding(table, history).is_none()))
        }
        Scored::AfterCues => cued,
        _ if cued || ask.is_some() => false,
        Scored::PenaltyDouble => standing.is_some_and(|s| !s.ours && doubles_for_penalty(history, s.bid)),
        Scored::Contract => match standing {
            None => false,
            Some(s) if !s.ours => !(call == Bid::Pass && passes_out(history)),
            Some(_) if call == Bid::Pass => !forced(table, history),
            Some(_) => call.same_suit(history[history.len() - 2]) || responding(table, history).is_none(),
        },
    }
}

/// Whether a pass after `history` would end the auction.  The judgement
/// does not take that pass for its own: it doubles only their game or more,
/// or after a redouble ([`doubles_for_penalty`]), and the table's last
/// resort there may be a double.
fn passes_out(history: &[Bid]) -> bool {
    history.len() >= 3 && history.ends_with(&[Bid::Pass, Bid::Pass]) && history[history.len() - 3].is_contract()
}

/// The situation in which the judgement asked with the last of `bids`, if
/// it is the judgement's ask.
fn asked_by_judgement(table: &Convention, bids: &[Bid]) -> Option<Arc<Situation>> {
    let &last = bids.last()?;
    if !may_ask(bids) {
        return None;
    }
    match table.refine(bids)? {
        Convention::Judging { situation, .. } if situation.is_ask(last) => Some(situation),
        _ => None,
    }
}

/// Whether the opponent's call after one of ours leaves us the auction: a
/// pass or a double.
fn leaves(call: Bid) -> bool {
    matches!(call, Bid::Pass | Bid::Double)
}

/// The ask that the seat to call after `history` answers, if partner asked
/// as the judgement and the opponent passed or doubled.
pub(crate) fn answering(table: &Convention, history: &[Bid]) -> Option<Ask> {
    let (&last, before) = history.split_last()?;
    if !leaves(last) {
        return None;
    }
    asked_by_judgement(table, before)?.ask
}

/// Whether the seat to call after `history` asked as the judgement, and
/// partner has answered, both with the opponents passing or doubling: the
/// situation in which it asked, and the step of the answer.  It is the
/// seat's own, by whose count it asked, and not the system's, by which
/// others read the ask (`Convention::with_aggression`).
fn placing(table: &Convention, history: &[Bid]) -> Option<(Arc<Situation>, usize)> {
    let n = history.len();
    if n < 4 || !leaves(history[n - 1]) || !leaves(history[n - 3]) {
        return None;
    }
    let step = asked_by_judgement(table, &history[..n - 3])?.ask?.step_of(history[n - 2])?;
    Some((table.situation(&history[..n - 4])?, step))
}

/// Whether partner placed the contract after the seat's answer to its ask,
/// and the opponent passed: the asker is captain, so the seat passes.
fn captained(table: &Convention, history: &[Bid]) -> bool {
    let n = history.len();
    n >= 6
        && may_ask(&history[..n - 5])
        && leaves(history[n - 1])
        && leaves(history[n - 3])
        && leaves(history[n - 5])
        && history[n - 2].is_contract()
        && asked_by_judgement(table, &history[..n - 5]).and_then(|asked| asked.ask).is_some_and(|ask| ask.step_of(history[n - 4]).is_some())
        && matches!(table.refine(&history[..n - 1]), Some(Convention::Judging { situation, .. }) if matches!(situation.kind, Kind::Place { .. }))
}

/// Whether the seat to call after `history` is in the judgement's ask, which
/// only the judgement describes: answering it, placing the contract after
/// the answer, or passing the asker's contract.
pub(crate) fn in_ask(table: &Convention, history: &[Bid]) -> bool {
    let n = history.len();
    // Cheap tests of the calls first, as every call of every auction asks.
    let shaped = [2, 4, 6].into_iter().any(|k| n >= k && may_ask(&history[..=n - k]));
    shaped && (answering(table, history).is_some() || placing(table, history).is_some() || captained(table, history))
}

/// What a hand needs before a cue bid starts a cue auction
/// ([`Situation::worth_cueing`]): where partner has forced to game, as over
/// Jacoby 2NT, only that slam beat game.
pub(crate) fn cueing_needs(forced: bool) -> &'static str {
    if forced {
        "slam to beat game if partner covers the missing controls"
    } else {
        "game to be worth bidding and slam to beat game if partner covers the missing controls"
    }
}

impl Situation {
    /// The situation after `history`, as `table` reads it, if the judgement
    /// weighs it ([`standing`]), weighing passing and those of `calls` that
    /// are bids in a suit or notrump up to game or of a slam, and a double
    /// for penalty ([`doubles_for_penalty`]).
    ///
    /// Or, when partner's last call was a bid of the judgement's and the
    /// opponent on the right has passed it, the situation in which the
    /// judgement weighs passing against those of `calls` that raise it.
    pub(crate) fn new(table: &Convention, history: &[Bid], calls: Vec<Bid>) -> Option<Situation> {
        let Standing { bid, ours, doubled, times } = standing(history)?;
        let mut forced = ours && forced(table, history);
        let mut passable = if ours { !forced } else { !passes_out(history) };
        let (caution, told) = table.judgement();
        let placing = placing(table, history);
        let (standing, kind) = match (placing, if ours { responding(table, history) } else { None }) {
            (Some((asked, step)), _) => (bid, Kind::Place { asked, step }),
            (None, Some((bid, bidder))) => (bid, Kind::Respond { bidder }),
            (None, None) => (bid, Kind::Compete),
        };
        // Where the judgement may ask: the table's ask among its calls
        // ([`asking::ask_after`]).
        let cue = super::cue::active(table, history);
        let ask = match &kind {
            Kind::Compete if !told => asking::ask_after(table, history),
            _ => None,
        }
        .filter(|ask| calls.contains(&ask.bid));
        let rivals: Vec<Bid> = match (ask, cue) {
            // Partner's sign-off is passed, which is always weighed.
            (_, Some(cue)) if cue.signed_off => Vec::new(),
            (_, Some(cue)) => vec![game_in(Some(cue.trumps))],
            (Some(_), None) => super::legal_bids(history).into_iter().filter(|&b| (up_to_game(b) || is_slam(b)) && !calls.contains(&b)).collect(),
            (None, _) => Vec::new(),
        };
        let calls: Vec<Bid> = match &kind {
            // After partner's answer, the contracts that the asker may place.
            Kind::Place { asked, step } => {
                let ask = asked.ask.expect("a situation that asked");
                (forced, passable) = (false, ask.continues(*step, bid));
                let mut placed: Vec<Bid> = calls.into_iter().filter(|&b| ask.continues(*step, b) && b != bid).collect();
                if passable {
                    placed.insert(0, Bid::Pass);
                }
                placed
            }
            _ => std::iter::once(Bid::Pass)
                .chain(calls.into_iter().filter(|&b| if b == Bid::Double { !ours && doubles_for_penalty(history, bid) } else { up_to_game(b) || is_slam(b) || ask.is_some_and(|ask| ask.bid == b) || (ours && passable && !doubled && invites::may_raise_to(bid, b)) }))
                .collect(),
        };
        // A slam in a cue auction that the judgement has no convention for,
        // which only the advice asks about, needs what the one in the agreed
        // suit does.
        const ANY: (HandValuation, HandValuation) = (HandValuation::MIN, HandValuation::MAX);
        let mut bids = [history, &[Bid::Pass]].concat();
        let mut needed = |call: Bid| {
            *bids.last_mut().unwrap() = call;
            // Few conventions ask anything, and matching their auctions is
            // cheaper than finding which one the call is weighed by.
            table.judged_options().find(|(_, entry)| entry.matches(&bids) && entry.bounds() != ANY)?;
            table.judged_option(&bids).map(|(_, entry)| entry.bounds()).filter(|&bounds| bounds != ANY)
        };
        let needs = calls
            .iter()
            .filter_map(|&call| {
                let slam = cue.filter(|_| is_slam(call)).map(|cue| Bid::Suit(6, cue.trumps));
                Some((call, needed(call).or_else(|| needed(slam?))?))
            })
            .collect();
        // The hands on the left, partner's, on the right and the seat's own
        // called 3, 2, 1 and 4 calls before the seat.
        let mut shown = [3, 2, 1, 0].map(|back| table.shown_bounds(history, back));
        defence::within_forty(&mut shown);
        let judged = [3, 2, 1].map(|back| table.judged_points(history, back));
        let mut hasher = std::hash::DefaultHasher::new();
        format!("{history:?}").hash(&mut hasher);
        // Partner's contract, if it is the bid that stands and partner's.
        let preempt = ours && history.iter().rposition(|b| b.is_contract()).and_then(|i| table.refine(&history[..=i])).is_some_and(|m| m.is_preempt());
        let forces_them = !ours && history.last().is_some_and(|b| b.is_contract()) && table.check_forcing(history) >= Forcing::Forcing;
        Some(Situation { standing, ours, doubled, times, passable, forced, preempt, forces_them, caution, aggression: table.aggression().in_eighths(), we_are_vulnerable: table.vulnerable().ours(history.len()), they_are_vulnerable: table.vulnerable().theirs(history.len()), system: table.system().and_then(|system| system.situation(history)), told, shown, judged, calls, seed: hasher.finish(), best: Mutex::default(), dealt: Mutex::default(), invitation: OnceLock::new(), public: OnceLock::new(), chosen: OnceLock::new(), own_calls: table.own_calls(history), made_by: Mutex::default(), cueing: Mutex::default(), ask, cue, needs, rivals, kind })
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

    /// The judgement's ask here, if `call` makes it.
    pub(crate) fn ask_by(&self, call: Bid) -> Option<Ask> {
        self.ask.filter(|ask| ask.bid == call)
    }

    /// Whether `call` is the judgement's ask here.
    fn is_ask(&self, call: Bid) -> bool {
        self.ask_by(call).is_some()
    }

    /// The game that either partner compares with asking or bidding slam,
    /// or once partner has signed off there, passing it.
    pub(crate) fn cue_signoff(&self) -> Option<Bid> {
        self.cue.map(|cue| if cue.signed_off { Bid::Pass } else { game_in(Some(cue.trumps)) })
    }

    /// A cue commits us to game. Start only if we would choose slam over
    /// game after learning that partner covers every missing side control.
    pub(super) fn worth_cueing(&self, hand: &Hand, trumps: Suit) -> bool {
        if let Some(&worth) = self.cueing.lock().unwrap().get(&(hand.cards, trumps)) {
            return worth;
        }
        let worth = self.work_out_cueing(hand, trumps);
        let mut remembered = self.cueing.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert((hand.cards, trumps), worth);
        worth
    }

    /// [`Situation::worth_cueing`], worked out.
    fn work_out_cueing(&self, hand: &Hand, trumps: Suit) -> bool {
        let hand = &Hand::from(hand.cards);
        let game = game_in(Some(trumps));
        let dealt = self.partners(hand.cards);
        if !self.forced {
            let partners: Vec<_> = dealt.iter().map(Opposite::Dealt).collect();
            // Above 3NT there is no way to return to it. Explore a minor
            // slam only when committing to the suit game is worthwhile.
            let notrump = game_in(None);
            let games: &[Bid] = if is_major(trumps) { &[game] } else { &[game, notrump] };
            let weighed = self.weigh_calls(
                games, Weighing::Placing { prune: true }, hand, &partners, None, &mut Worked::default(), false,
            ).0;
            let Some(suit_game) = weighed.iter().find(|w| w.call == game && w.score > 0.0) else {
                return false;
            };
            if weighed.iter().any(|w| w.call == notrump && w.score > suit_game.score) {
                return false;
            }
        }
        self.slam_gain_with_controls(hand, trumps, &dealt)
            .is_some_and(|gain| gain > 0.0)
    }

    /// The IMPs six of trumps gains over game when partner's hand fits the
    /// auction and has every missing side control, as an ace or a void.
    fn slam_gain_with_controls(&self, hand: &Hand, trumps: Suit, dealt: &[HandValuation]) -> Option<f64> {
        let [left, (mut min, max), right, _] = self.shown;
        for suit in Suit::ALL.into_iter().filter(|&suit| suit != trumps) {
            if hand.first_round_control[suit] == 0 {
                if max.first_round_control[suit] == 0 {
                    return None;
                }
                min.first_round_control[suit] = 1;
            }
        }
        let mut partners: Vec<_> = dealt.iter().copied().filter(|p| p.within(min, max)).collect();
        // All the favorable controls together can be rare in the original
        // sample. Deal for them explicitly, keeping the auction's bounds.
        if partners.len() < ENOUGH {
            let mut rng = self.rng((hand.cards, trumps));
            let mut cards: Vec<Card> = (Cards::ALL - hand.cards).into_iter().collect();
            let conditioned = deal_three(&mut cards, [&(min, max), &right, &left], DEALT, DEALT * ATTEMPTS, &mut rng);
            if conditioned.len() > partners.len() {
                partners = conditioned;
            }
        }
        if partners.is_empty() {
            return None;
        }
        let game = game_in(Some(trumps));
        let slam = Bid::Suit(6, trumps);
        let partners: Vec<_> = partners.iter().map(Opposite::Dealt).collect();
        let weighed = self.weigh_calls(
            &[game, slam],
            Weighing::Placing { prune: true },
            hand,
            &partners,
            None,
            &mut Worked::default(),
            false,
        ).0;
        let score = |call| weighed.iter().find(|w| w.call == call).map(|w| w.score);
        Some(score(slam)? - score(game)?)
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
        let mut rng = self.rng(hand.cards);
        let mut cards: Vec<Card> = (Cards::ALL - hand.cards).into_iter().collect();
        let mut partners = deal_three(&mut cards, [&partner, right, left], DEALT, DEALT * ATTEMPTS, &mut rng);
        if partners.is_empty() {
            partners = deal_three(&mut cards, [&partner, &any, &any], DEALT, DEALT * ATTEMPTS, &mut rng);
        }
        if partners.is_empty() {
            return None;
        }
        let partners: Vec<Opposite> = partners.iter().map(Opposite::Dealt).collect();
        let weighed = match &self.kind {
            Kind::Compete => self.weigh_over(hand, &partners, None, &mut Worked::default()),
            Kind::Respond { .. } => self.weigh_raises(hand, &partners),
            Kind::Place { .. } => return None,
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
        if let Kind::Place { asked, step } = &self.kind {
            return asked.weigh_placement(hand, *step, without);
        }
        self.with_partners(hand, |partners| match &self.kind {
            Kind::Compete => self.weigh_over(hand, partners, without, &mut Worked::default()),
            Kind::Respond { .. } => self.weigh_raises(hand, partners),
            Kind::Place { .. } => unreachable!("weighed above"),
        })
    }

    /// After partner's answer `step` to the ask that the judgement made in
    /// this situation, the contracts that the seat may place, against
    /// partner's hands dealt here that give that answer
    /// ([`Situation::weigh_ask`]).  Each is scored against passing in this
    /// situation; a contract that partner's answer itself leaves is passing.
    fn weigh_placement(&self, hand: &Hand, step: usize, without: Option<Part>) -> Vec<Weighed> {
        let ask = self.ask.expect("a situation that asked");
        let dealt = self.partners(hand.cards);
        let again;
        let mut answering: Vec<Opposite<'_>> = dealt.iter().filter(|p| ask.step(p) == step).map(Opposite::Dealt).collect();
        if answering.is_empty() {
            // None of the hands dealt gives that answer: deal partner's
            // hands again to give it, or failing that, go by all of them.
            again = self.deal_answering(hand.cards, ask, step);
            answering = if again.is_empty() { dealt.iter() } else { again.iter() }.map(Opposite::Dealt).collect();
        }
        let answer = ask.answer(step);
        let mut placed = self.weigh_continuations(ask, step, hand, &answering, without, &mut Worked::default());
        for w in &mut placed {
            if w.call == answer {
                w.call = Bid::Pass;
            }
        }
        placed
    }

    /// Partner's hands dealt from the cards that the seat does not hold,
    /// `held`, to fit both what the calls have shown and the answer `step`
    /// to `ask`, when none of those of [`Situation::partners`] gives it.  If
    /// none is found, the answer is trusted over partner's earlier calls,
    /// whose points are dropped and lengths kept, and the opponents' too.
    fn deal_answering(&self, held: Cards, ask: Ask, step: usize) -> Vec<HandValuation> {
        let [left, partner, right, _] = &self.shown;
        let mut rng = self.rng((held, step));
        let mut cards: Vec<Card> = (Cards::ALL - held).into_iter().collect();
        let (mut lengths, any) = ((HandValuation::MIN, HandValuation::MAX), (HandValuation::MIN, HandValuation::MAX));
        (lengths.0.length, lengths.1.length) = (partner.0.length, partner.1.length);
        let mut deal = |partner: &(HandValuation, HandValuation), others: [&(HandValuation, HandValuation); 2]| -> Vec<HandValuation> {
            ask.fits(step)
                .iter()
                .flat_map(|fit| {
                    let bounds = (partner.0.max(fit.min), partner.1.min(fit.max));
                    deal_three(&mut cards, [&bounds, others[0], others[1]], DEALT, DEALT * ATTEMPTS, &mut rng)
                })
                .filter(|p| ask.step(p) == step)
                .collect()
        };
        let dealt = deal(partner, [right, left]);
        if dealt.is_empty() { deal(&lengths, [&any, &any]) } else { dealt }
    }

    /// The contracts that the seat may place after partner's answer `step`
    /// to `ask` ([`Ask::continues`], the answer itself among them), each
    /// scored against passing in this situation, against `partners`, those
    /// that give that answer.  With no suit agreed, a suit only where the
    /// seat's hand is long enough to bid it.  A slam that the judgement
    /// would not weigh is left out unless nothing else is left, as when the
    /// answer is above five of the suit.
    fn weigh_continuations(&self, ask: Ask, step: usize, mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let calls: Vec<Bid> = ask
            .continuations(step)
            .into_iter()
            .filter(|&call| ask.trumps.is_some() || trump(call).is_none() || self.long_enough(mine, call))
            .collect();
        if calls.is_empty() {
            return Vec::new();
        }
        let mut weighed = self.weigh_calls(&calls, Weighing::Placing { prune: true }, mine, partners, without, worked, false).0;
        weighed.remove(0);
        if weighed.is_empty() {
            weighed = self.weigh_calls(&calls, Weighing::Placing { prune: false }, mine, partners, without, worked, false).0;
            weighed.remove(0);
        }
        weighed
    }

    /// What asking with `ask` gains over passing:
    /// `partners` are grouped by the answer that each gives, and after each
    /// answer the seat places the contract best against that answer's hands
    /// ([`Situation::weigh_continuations`]); the ask scores the mean of
    /// those, each answer weighed by its share of `partners`.
    fn weigh_ask(&self, ask: Ask, mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked) -> Weighed {
        let mut weighed = Weighed::new(ask.bid, ask.bid);
        for step in 0..ask.steps() {
            let answering: Vec<Opposite<'_>> = partners
                .iter()
                .copied()
                .filter(|p| match p {
                    Opposite::Dealt(dealt) => ask.step(dealt) == step,
                    Opposite::Told(_) => unreachable!("the judgement asks only against partner's hands dealt"),
                })
                .collect();
            if answering.is_empty() {
                continue;
            }
            let share = answering.len() as f64 / partners.len() as f64;
            let placed = self.weigh_continuations(ask, step, mine, &answering, without, worked);
            match placed.iter().max_by(|a, b| a.score.total_cmp(&b.score)) {
                Some(best) => weighed.add(share, best.chance, best.score, best.count),
                // Nothing to place after this answer: asking is no use.
                None => return Weighed { score: f64::NEG_INFINITY, ..weighed },
            }
        }
        weighed
    }

    /// `weigh` of the partners that the judgement weighs against for
    /// `hand`: partner as the calls have told it, or partner's hands dealt
    /// to fit them ([`Situation::partners`]).
    fn with_partners<T>(&self, hand: &Hand, weigh: impl FnOnce(&[Opposite<'_>]) -> T) -> T {
        if self.told {
            let told = Told::new(&self.shown, &self.judged, hand);
            weigh(&[Opposite::Told(&told)])
        } else {
            let dealt = self.partners(hand.cards);
            weigh(&dealt.iter().map(Opposite::Dealt).collect::<Vec<_>>())
        }
    }

    /// [`Situation::weigh_without`] where the seat competes, for a hand of
    /// values `mine`, all that the weighing needs of the hand, against
    /// `partners`.  What a pair of hands gives
    /// depends only on the counts and fits of the standing contract and ours, which
    /// come round again and again, so it is worked out once for each and
    /// kept in `worked`.
    fn weigh_over(&self, mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let meets = |call: Bid| self.needs_of(call).is_none_or(|(min, max)| mine.within(min, max));
        let calls: Vec<Bid> = self.calls.iter().chain(&self.rivals).copied().filter(|&call| meets(call)).collect();
        let mut weighed = self.weigh_halves(&calls, mine, partners, without, worked);
        if let Some(ask) = self.ask.filter(|ask| meets(ask.bid) && self.knows_a_fit(mine)) {
            weighed.push(self.weigh_ask(ask, mine, partners, without, worked));
        }
        weighed
    }

    /// What the convention that `call` is weighed by asks of the hand, if
    /// anything.
    fn needs_of(&self, call: Bid) -> Option<(HandValuation, HandValuation)> {
        self.needs.iter().find(|(c, _)| *c == call).map(|&(_, bounds)| bounds)
    }

    /// Whether a hand of values `mine` may ask here: by Gerber, whose
    /// contracts are in notrump as much as a suit, with a suit agreed, or
    /// for a feature, all of which need no fit
    /// ([`Ask::needs_a_fit`](asking::Ask)); with none agreed, when it holds eight cards with the fewest that partner has
    /// shown of the suit that the ask takes for trumps (of any suit, by plain
    /// Blackwood), and cannot agree it below game.  Players agree a
    /// suit before they ask where they can, and the forcing bids that would
    /// look for a fit, or agree one, which the judgement counts as
    /// contracts, are worth more than it can tell.
    fn knows_a_fit(&self, mine: &HandValuation) -> bool {
        let fits = |suit: Suit| {
            let cheapest = (1..=7).map(|level| Bid::Suit(level, suit)).find(|&bid| bid > self.standing);
            mine.length[suit] + self.shown[1].0.length[suit] >= super::explore::TRUMPS
                && cheapest.is_none_or(|bid| !up_to_game(bid) || is_game(bid))
        };
        match self.ask {
            None => false,
            Some(ask) if !ask.needs_a_fit => true,
            Some(Ask { trumps: Some(trumps), .. }) => fits(trumps),
            Some(Ask { trumps: None, .. }) => Suit::ALL.into_iter().any(fits),
        }
    }

    /// [`Situation::weigh_over`] of `calls` without the ask.  Over their
    /// game or more, a bid has to gain with partner weak and with partner
    /// strong: with few points between us they would make their contract and
    /// we go down in ours, and with many the other way round.  It is weighed
    /// with the lower and the upper half of partner's hands, by high-card
    /// points, and scores the lesser gain.
    fn weigh_halves(&self, calls: &[Bid], mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let all = |worked: &mut Worked| self.weigh_calls(calls, Weighing::Competing, mine, partners, without, worked, false).0;
        if self.ours || defence::Kind::of(self.standing).is_none() {
            return all(worked);
        }
        let ends: [Told; 2];
        let (low, high): (Vec<Opposite<'_>>, Vec<Opposite<'_>>) = match partners {
            [Opposite::Told(told)] => {
                ends = [told.plus(-told.spread), told.plus(told.spread)];
                (vec![Opposite::Told(&ends[0])], vec![Opposite::Told(&ends[1])])
            }
            _ => {
                let mut low = partners.to_vec();
                low.sort_by(|a, b| a.points().total_cmp(&b.points()));
                let high = low.split_off(low.len() / 2);
                (low, high)
            }
        };
        if low.is_empty() {
            return all(worked);
        }
        let mean = |half: &[Opposite<'_>]| half.iter().map(|p| p.points()).sum::<f64>() / half.len() as f64;
        let points = [mean(&low), mean(&high)];
        let (low, low_tricks) = self.weigh_calls(calls, Weighing::Competing, mine, &low, without, worked, true);
        let (high, high_tricks) = self.weigh_calls(calls, Weighing::Competing, mine, &high, without, worked, true);
        let theirs = [low[0].chance, high[0].chance];
        let tricks = [low_tricks, high_tricks];
        // A slam is weighed only where its count gives it hope enough
        // ([`Situation::weigh_slams`]), so the two halves may weigh different
        // calls; one that only a half weighs is not good either way.
        low.into_iter()
            .filter_map(|l| Some((high.iter().find(|h| h.call == l.call)?.clone(), l)))
            .map(|(h, l)| {
                let end = |w: &Weighed, i: usize| {
                    // A bid that partner told answers as an invitation has no
                    // chances of its own tricks.
                    let made_by = tricks[i].iter().find(|(call, at_least)| *call == w.call && !at_least.is_empty()).map(|(_, at_least)| {
                        let likely = at_least.iter().rposition(|&chance| chance >= 0.5).unwrap_or(0);
                        likely as i64 - (w.contract.level().unwrap() + 6) as i64
                    });
                    End { partner: points[i], theirs: theirs[i], score: w.score, made_by }
                };
                let ends = (l.call != Bid::Pass && l.call != Bid::Double).then(|| [end(&l, 0), end(&h, 1)]);
                Weighed { chance: (l.chance + h.chance) / 2.0, score: l.score.min(h.score), count: (l.count + h.count) / 2.0, ends, ..l }
            })
            .collect()
    }

    /// [`Situation::weigh_over`] of `calls`, passing first, as `weighing`
    /// says, without the ask; and if `tricks`, for each bid up to game, the
    /// chances that we take at least each number of tricks, the mean over
    /// `partners`.
    #[expect(clippy::too_many_arguments, reason = "the weighing's parts, as weigh_over passes them")]
    fn weigh_calls(&self, calls: &[Bid], weighing: Weighing, mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked, tricks: bool) -> (Vec<Weighed>, Vec<(Bid, Vec<f64>)>) {
        let share = 1.0 / partners.len() as f64;
        let (standing, ours) = (self.standing, self.ours);
        let doubling = self.opponents_have_shown_strength();
        let placing = matches!(weighing, Weighing::Placing { .. });
        let mut pass = Weighed::new(Bid::Pass, standing);
        // A penalty double of their contract, which leaves it doubled, by our
        // defence with partner at the least that the calls have shown.
        // After a redouble, a double of their part-score is for penalty too
        // ([`doubles_for_penalty`]), which the defence has no lines for: it
        // is weighed by their count with each of partner's hands, the same as
        // passing it.
        let doubles = calls.contains(&Bid::Double);
        let part_score_double = doubles && defence::Kind::of(standing).is_none();
        let mut double = if part_score_double { Some(Weighed::new(Bid::Double, standing)) } else { doubles.then(|| self.doubled(mine)).flatten() };
        let mut bids: Vec<Weighed> = calls
            .iter()
            .filter(|&&call| call != Bid::Pass && call != Bid::Double && !self.is_ask(call) && !is_slam(call) && (placing || self.long_enough(mine, call)))
            .map(|&call| Weighed::new(call, call))
            .collect();
        // Which bids invite, as partner makes of them what it will.
        let invites: Vec<Option<Invitation>> = bids.iter().map(|w| if placing { None } else { self.invitation_by(w.call) }).collect();
        let mut at_tricks: Vec<(Bid, Vec<f64>)> = if tricks { bids.iter().map(|w| (w.call, Vec::new())).collect() } else { Vec::new() };
        for &partner in partners {
            let losers = self.standing_losers(mine, partner);
            let (standing_key, standing_count, &(standing_made, ref passed)) = self.passed_with(&mut worked.passed, mine, partner, without, losers, doubling);
            let risk = if ours { self.caution * (1.0 - standing_made) } else { 0.0 };
            pass.add(share, standing_made, -risk, standing_count);
            if let (true, Some(double)) = (part_score_double, &mut double) {
                let (fit, count, slam) = self.standing_counts(mine, partner, without);
                let chances = self.standing_chances(false, fit, count, slam, losers);
                let gain = same_tricks(&self.passed_outcomes(standing, 2, &chances), &self.passed_outcomes(standing, 1, &chances));
                double.add(share, standing_made, gain, count);
            }
            // Each strain's count, once for all its levels, the suits by
            // their number and notrump after them.
            let mut by_strain: [Option<f64>; 5] = Default::default();
            if ours {
                // Partner's contract is counted the same as our bids in its strain.
                by_strain[trump(standing).map_or(4, |suit| suit as usize)] = Some(standing_count);
            }
            for (i, (w, invitation)) in bids.iter_mut().zip(&invites).enumerate() {
                let strain = trump(w.call);
                let our_fit = partner.fit(mine, strain, true);
                if let (Opposite::Told(told), Some(invitation)) = (partner, invitation) {
                    // Partner told goes on to game with the upper half of
                    // its range and stops with the lower, each counted at
                    // its middle.
                    for (half, end) in [(-told.spread, w.call), (told.spread, invitation.game)] {
                        let told = told.plus(half);
                        let count = self.counted(mine, Opposite::Told(&told), strain, true, without);
                        let (chance, gain) = self.raise_gain(&mut worked.gains, end, doubling, mine, Opposite::Told(&told), (our_fit, count), standing_key, passed, without);
                        w.add(share / 2.0, chance, gain - self.caution * (1.0 - chance), count);
                    }
                    continue;
                }
                let count = *by_strain[strain.map_or(4, |suit| suit as usize)].get_or_insert_with(|| self.counted(mine, partner, strain, true, without));
                // An invitation is what partner makes of it: the game (or
                // 6NT), or the raise itself.
                let accepted = match partner {
                    Opposite::Dealt(dealt) => invitation.filter(|i| i.accepts(dealt, Default::default())).map(|i| i.game),
                    Opposite::Told(_) => None,
                };
                let end = accepted.unwrap_or(w.call);
                let (chance, gain) = self.raise_gain(&mut worked.gains, end, doubling, mine, partner, (our_fit, count), standing_key, passed, without);
                w.add(share, chance, gain - self.caution * (1.0 - chance), count);
                if tricks {
                    let at_least = self.game_chances(true, our_fit, count);
                    let mean = &mut at_tricks[i].1;
                    mean.resize(mean.len().max(at_least.len()), 0.0);
                    mean.iter_mut().zip(at_least).for_each(|(m, c)| *m += share * c);
                }
            }
        }
        bids.extend(self.weigh_slams(calls, weighing, mine, partners, without, worked));
        (against_passing(std::iter::once(pass).chain(double).chain(bids).collect()), at_tricks)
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
    /// those of [`Situation::standing_losers`].  Their contract of game or
    /// more is weighed by our defence instead ([`defence`]), with this hand
    /// of partner's, the same as our contracts are counted with.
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
        let defended = self.defended(mine, partner.points());
        let standing_key = match defended {
            // Bit 39 is above the losers and below where `gain_with` puts
            // our contract's key, so it tells a defended key from a count.
            Some((defence, _)) => key(None, (8.0 * defence).round() / 8.0) | 1 << 39,
            None => key(fit, count) | slam.map_or(0, |slam| key(fit, slam) << 16 | (losers.min(3) as u64 + 1) << 32),
        };
        let value = worked.entry(standing_key).or_insert_with(|| {
            let chances = match defended {
                Some((_, chances)) => chances,
                None => self.standing_chances(self.ours, fit, count, slam, losers),
            };
            let passed = self.standing_outcomes(doubling, &chances);
            // Most outcomes of a contract have no chance at all, as the
            // sheet's chances reach 0% and 100% eight points either side of a
            // threshold, so only the others are scored against each other.
            (made(&passed, self.standing), passed.into_iter().filter(|&(q, _)| q > 0.0).collect())
        });
        (standing_key, count, value)
    }

    /// Their contract of game or more as our defence counts it, with partner
    /// holding `partner` high-card points: the defence, and the chances that
    /// they take at least each number of tricks ([`defence::chances`]).
    /// `None` for partner's contract or theirs below game.
    fn defended(&self, mine: &HandValuation, partner: f64) -> Option<(f64, Vec<f64>)> {
        if self.ours {
            return None;
        }
        let defence = defence::defence(mine, partner, trump(self.standing));
        Some((defence, defence::chances(self.standing, defence)?))
    }

    /// What our defence counts of `hand` against their contract when it
    /// weighs a double ([`defence`]): the hand's suit high card points in
    /// their trumps, or high-card points at notrump; the least high-card
    /// points that the calls let partner hold; the hand's quick tricks; and
    /// the defence.  `None` for partner's contract or theirs below game.
    pub(crate) fn double_defence(&self, hand: &HandValuation) -> Option<(u8, f64, u8, f64)> {
        if self.ours || defence::Kind::of(self.standing).is_none() {
            return None;
        }
        let strain = trump(self.standing);
        let partner = defence::partner_least(&self.shown, hand);
        Some((strain.map_or(hand.hcp, |suit| hand.shcp_in[suit]), partner, defence::quick_tricks(hand, strain), defence::defence(hand, partner, strain)))
    }

    /// A penalty double of their contract, by our defence with partner at
    /// the least that the calls have shown: doubled, it takes the same
    /// tricks.  `None` below game, which the defence does not count.
    fn doubled(&self, mine: &HandValuation) -> Option<Weighed> {
        let (defence, chances) = self.defended(mine, defence::partner_least(&self.shown, mine))?;
        let standing = self.standing;
        let need = standing.level()? + 6;
        let score = same_tricks(&self.passed_outcomes(standing, 2, &chances), &self.passed_outcomes(standing, 1, &chances));
        Some(Weighed { call: Bid::Double, contract: standing, chance: chances[need], score, count: defence, ends: None })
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

    /// [`Situation::gain_with`] of our `contract`, but for a contract beyond
    /// the count up to game ([`beyond_count`]), as the quantitative 4NT and
    /// the 6NT that it invites, by the count for slams too
    /// ([`Situation::trick_chances`]), with `partner` opposite `mine`.
    #[expect(clippy::too_many_arguments, reason = "what gain_with needs, and the hands for the count for slams")]
    fn raise_gain(&self, gains: &mut HashMap<u64, (f64, f64), Mixed>, contract: Bid, doubling: bool, mine: &HandValuation, partner: Opposite<'_>, (fit, count): (Option<usize>, f64), standing_key: u64, passed: &[(f64, i32)], without: Option<Part>) -> (f64, f64) {
        if !beyond_count(contract) {
            return self.gain_with(gains, contract, doubling, (fit, count), standing_key, passed);
        }
        let strain = trump(contract);
        let slam = self.slam_counted(mine, partner, strain, true, without);
        let chances = self.trick_chances(true, fit, count, slam, self.losers_with(mine, partner, strain));
        self.gain_over_passing(contract, doubling, &chances, passed)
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
        let aggression = if ours { self.aggression.points(strain) } else { 0.0 };
        aggression + match partner {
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

    /// The quick losers that count against the contract that passing leaves,
    /// with `partner` opposite: those of partner's contract above game, and
    /// otherwise none.
    fn standing_losers(&self, mine: &HandValuation, partner: Opposite<'_>) -> usize {
        if self.ours && beyond_count(self.standing) { self.losers_with(mine, partner, trump(self.standing)) } else { 0 }
    }

    /// The quick losers in `strain` with `partner` opposite `mine`: exactly
    /// against a hand dealt for partner, as the slam lines were fitted, which
    /// leave out the slams that have more than they can spare
    /// ([`quick_losers`]); against partner told, the fewest that any hand
    /// within what the calls have shown allows.
    fn losers_with(&self, mine: &HandValuation, partner: Opposite<'_>, strain: Option<Suit>) -> usize {
        match partner {
            Opposite::Dealt(dealt) => quick_losers(mine, dealt, strain),
            Opposite::Told(_) => self.quick_losers(mine, strain),
        }
    }

    /// Our side's scores of the contract that passing leaves, with their
    /// chances, from the chances that its declarer takes at least each number
    /// of tricks from none.
    fn standing_outcomes(&self, doubling: bool, at_least: &[f64]) -> Outcomes {
        let (standing, times) = (self.standing, self.times);
        let (level, strain) = (standing.level().unwrap(), trump(standing));
        match (self.ours, times) {
            (false, _) => self.passed_outcomes(standing, times, at_least),
            (true, 1) => self.competing_outcomes(standing, doubling, at_least),
            (true, _) => outcomes(at_least, |tricks| score_times(self.we_are_vulnerable, level, strain, times, tricks)),
        }
    }

    /// The chance that our `contract` makes and the IMPs that it is expected
    /// to gain over passing, from the chances that we take at least each
    /// number of tricks in it, `chances`, against `passed`, the outcomes of
    /// passing that have a chance.  In the strain of partner's contract, the
    /// two take the same tricks, so passing is scored on `chances` instead.
    fn gain_over_passing(&self, contract: Bid, doubling: bool, chances: &[f64], passed: &[(f64, i32)]) -> (f64, f64) {
        let bid = self.competing_outcomes(contract, doubling, chances);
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
    fn weigh_slams(&self, calls: &[Bid], weighing: Weighing, mine: &HandValuation, partners: &[Opposite<'_>], without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let placing = matches!(weighing, Weighing::Placing { .. });
        let prune = !matches!(weighing, Weighing::Placing { prune: false });
        let slam_calls = || calls.iter().copied().filter(|&call| is_slam(call) && (placing || self.long_enough(mine, call)));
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
        for strain in STRAINS {
            let mut slams: Vec<Weighed> = slam_calls().filter(|&call| trump(call) == strain).map(|call| Weighed::new(call, call)).collect();
            if slams.is_empty() {
                continue;
            }
            let trumps = strain.map_or(0.0, |suit| share * partners.iter().map(|p| (p.length(suit) - 3.0).max(0.0)).sum::<f64>());
            if prune && own_count(mine, strain) + self.aggression.points(strain) + partner_hcp + trumps + most_shown_short < SLAM_COUNT {
                continue;
            }
            let losers = self.quick_losers(mine, strain);
            slams.retain(|w| !prune || !too_many_losers(w.call.level().unwrap() + 6, losers));
            if slams.is_empty() {
                continue;
            }
            // The count for slams alone says no less than what is weighed
            // below, so a slam that it gives too little chance is left out
            // before its outcomes are scored.
            let counts: Vec<(Option<usize>, f64, usize)> = partners
                .iter()
                .map(|&partner| (partner.fit(mine, strain, true), self.slam_counted(mine, partner, strain, true, without), self.losers_with(mine, partner, strain)))
                .collect();
            slams.retain(|w| {
                let tricks = w.call.level().unwrap() + 6;
                let chance = |&(fit, count, losers): &(Option<usize>, f64, usize)| if too_many_losers(tricks, losers) { 0.0 } else { self.slam_chance(true, fit, tricks, count) };
                !prune || share * counts.iter().map(chance).sum::<f64>() >= SLAM_HOPE
            });
            if slams.is_empty() {
                continue;
            }
            slams.sort_by_key(|w| w.call);
            for (&partner, &(our_fit, slam, losers)) in partners.iter().zip(&counts) {
                let count = self.counted(mine, partner, strain, true, without);
                let chances = self.trick_chances(true, our_fit, count, slam, losers);
                let standing_losers = self.standing_losers(mine, partner);
                let (standing_key, _, (_, passed)) = self.passed_with(&mut worked.passed, mine, partner, without, standing_losers, doubling);
                // What the contract below the slams in this strain gains over
                // passing, and its outcomes; each slam gains over the one
                // below it.  Where the game cannot be bid, the first slam is
                // weighed against passing.
                let game = game_in(strain);
                let (mut gain, mut below) = if game > standing {
                    let gain = self.gain_with(&mut worked.gains, game, doubling, (our_fit, count), standing_key, passed).1;
                    (gain, Some(self.competing_outcomes(game, doubling, &chances)))
                } else {
                    (0.0, None)
                };
                for w in &mut slams {
                    let bid = self.competing_outcomes(w.call, doubling, &chances);
                    gain += match &below {
                        Some(below) => same_tricks(&bid, below),
                        None => self.gain_over_passing(w.call, doubling, &chances, passed).1,
                    };
                    let chance = made(&bid, w.call);
                    w.add(share, chance, gain - self.caution * (1.0 - chance), slam);
                    below = Some(bid);
                }
            }
            weighed.extend(slams.into_iter().filter(|w| !prune || w.chance >= SLAM_HOPE));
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
            let passed = self.competing_outcomes(standing, doubling, &chances);
            let stands = made(&passed, standing);
            pass.add(share, stands, -self.caution * (1.0 - stands), count);
            for w in &mut bids {
                let raised = self.competing_outcomes(w.call, doubling, &chances);
                let gain = same_tricks(&raised, &passed);
                let chance = made(&raised, w.call);
                w.add(share, chance, gain - self.caution * (1.0 - chance), count);
            }
        }
        bids.extend(self.weigh_slams(&self.calls, Weighing::Competing, mine, partners, None, &mut Worked::default()).into_iter().filter(|w| trump(w.call) == strain));
        against_passing(std::iter::once(pass).chain(bids).collect())
    }

    /// Partner's bid that the seat responds to, if it does.
    pub(crate) fn responding_to(&self) -> Option<Bid> {
        matches!(self.kind, Kind::Respond { .. }).then_some(self.standing)
    }

    /// Whether partner's bid forces the seat to bid.
    pub(crate) fn is_forced(&self) -> bool {
        self.forced
    }

    /// Whether the contract that stands is the opponents' bid that forces
    /// their partner to bid again, so that passing does not leave it.
    pub(crate) fn forces_them(&self) -> bool {
        self.forces_them
    }

    /// Whether the contract that passing leaves is partner's.
    pub(crate) fn standing_is_ours(&self) -> bool {
        self.ours
    }

    /// A random number generator seeded from the auction and `key`, so
    /// that the same situation deals the same hands every time.  The key's
    /// fields are hashed after the seed, as one tuple with it.
    fn rng(&self, key: impl Hash) -> rand::rngs::StdRng {
        let mut hasher = std::hash::DefaultHasher::new();
        (self.seed, key).hash(&mut hasher);
        rand::rngs::StdRng::seed_from_u64(hasher.finish())
    }

    /// The contract that stands, which passing leaves.
    pub(crate) fn standing(&self) -> Bid {
        self.standing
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
            let mut rng = self.rng(());
            let (mut partners, mut seats, mut tried) = (Vec::with_capacity(DEALT), Vec::with_capacity(SEATS), 0);
            for bounds in [[partner, right, left, own], [partner, &any, &any, &any], [&any; 4]] {
                if partners.is_empty() {
                    tried = deal(&mut cards, &bounds, SHUFFLES, &mut rng, |hands| {
                        if partners.len() < DEALT {
                            partners.push(hands[0]);
                        }
                        seats.push(hands[3]);
                        seats.len() < SEATS
                    });
                }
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
    /// After [`DEALT`] × [`ATTEMPTS`] tries it keeps however many fit, and
    /// where they are fewer than [`ENOUGH`], as opposite a strong notrump,
    /// it deals more with partner's hand drawn suit by suit to fit its
    /// lengths and points ([`deal_three_by_suits`]), which deals the same
    /// hands as likely but finds more of them where they are rare.  If none fit, the
    /// calls are as good as impossible with the seat's hand, and
    /// partner's hands are dealt to fit partner's calls alone, then in a cue
    /// auction to fit only the side controls that partner has shown and
    /// denied, and at last at random, so that there are always some.
    ///
    /// In response to partner's judged bid, only those of these hands with
    /// which the judgement makes that bid ([`Situation::choose`]) are kept,
    /// dealing more while they are fewer than [`ENOUGH`], or all that were
    /// dealt first if none is found.  A bid that the judgement makes with
    /// none of the hands in the auction's deals ([`Situation::band`]) shows
    /// only its length, so all the hands dealt stand for it.
    fn partners(&self, held: Cards) -> Arc<Vec<HandValuation>> {
        if let Some(partners) = self.dealt.lock().unwrap().get(&held) {
            return partners.clone();
        }
        let [left, partner, right, _] = &self.shown;
        let any = (HandValuation::MIN, HandValuation::MAX);
        let mut rng = self.rng(held);
        let mut cards: Vec<Card> = (Cards::ALL - held).into_iter().collect();
        let mut deal = |bounds: [&(HandValuation, HandValuation); 3]| {
            let mut dealt = deal_three(&mut cards, bounds, DEALT, DEALT * ATTEMPTS, &mut rng);
            if dealt.len() < ENOUGH {
                // Partner's hands are rare: deal them suit by suit.
                dealt.extend(deal_three_by_suits(&cards, bounds, DEALT - dealt.len(), DEALT * ATTEMPTS, &mut rng));
            }
            dealt
        };
        let mut bounds = [partner, right, left];
        let mut partners = deal(bounds);
        if partners.is_empty() {
            bounds = [partner, &any, &any];
            partners = deal(bounds);
        }
        // In a cue auction the controls that partner has shown and denied
        // matter most to the slam, so they are kept as long as they can be.
        let controls = self.cue.map(|_| {
            let (mut min, mut max) = any;
            min.first_round_control = partner.0.first_round_control;
            max.first_round_control = partner.1.first_round_control;
            (min, max)
        });
        if let (true, Some(controls)) = (partners.is_empty(), &controls) {
            bounds = [controls, &any, &any];
            partners = deal(bounds);
        }
        if partners.is_empty() {
            bounds = [&any; 3];
            partners = deal(bounds);
        }
        if let Kind::Respond { bidder } = &self.kind {
            if bidder.band(self.standing, true).is_some() {
                let mut worked = Worked::default();
                let mut makes = |hand: &HandValuation| {
                    let weighed = bidder.weigh_in_auction(bidder.public(), hand, &mut worked);
                    bidder.with_last_resort(&weighed, |call| bidder.shows(call, hand)) == self.standing
                };
                let mut making: Vec<HandValuation> = partners.iter().copied().filter(&mut makes).collect();
                for _ in 1..DEALINGS {
                    if making.len() >= ENOUGH {
                        break;
                    }
                    making.extend(deal(bounds).into_iter().filter(&mut makes));
                }
                if !making.is_empty() {
                    partners = making;
                }
            }
        }
        let partners = Arc::new(partners);
        let mut remembered = self.dealt.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert(held, partners.clone());
        partners
    }

    /// [`Situation::weigh_over`] partner's hands in the auction's deals
    /// ([`Situation::public`]), or partner as the calls have told it, for a
    /// hand of `values`.
    fn weigh_in_auction(&self, public: &Public, values: &HandValuation, worked: &mut Worked) -> Vec<Weighed> {
        let weigh = |partners: &[Opposite<'_>], worked: &mut Worked| match &self.kind {
            Kind::Compete => self.weigh_over(values, partners, None, worked),
            Kind::Respond { .. } => self.weigh_raises(values, partners),
            Kind::Place { .. } => unreachable!("a placement after an ask shows no band"),
        };
        if self.told {
            let told = Told::new(&self.shown, &self.judged, values);
            return weigh(&[Opposite::Told(&told)], worked);
        }
        let partners: Vec<Opposite> = public.partners.iter().map(Opposite::Dealt).collect();
        weigh(&partners, worked)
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
    /// The deals are made again only if `deal_again`.  A contract placed
    /// after an ask is made by none, as it shows no band.
    fn making_hands(&self, call: Bid, beyond: bool, deal_again: bool) -> Arc<Vec<HandValuation>> {
        if matches!(self.kind, Kind::Place { .. }) {
            return Arc::default();
        }
        if let Some((_, _, hands)) = self.made_by.lock().unwrap().iter().find(|(c, b, _)| *c == call && *b == beyond) {
            return hands.clone();
        }
        let makes = |c: Bid| c == call || (beyond && is_game(call) && is_slam(c) && trump(c) == trump(call));
        let pick = |public: &Public, chosen: &[Bid]| -> Vec<HandValuation> { public.seats.iter().zip(chosen).filter(|&(_, &c)| makes(c)).map(|(seat, _)| *seat).collect() };
        let mut hands = pick(self.public(), self.chosen());
        if hands.is_empty() && !deal_again {
            return Arc::new(hands);
        }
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

    /// This situation as everyone reads it.
    fn as_read(&self) -> &Situation {
        self.system.as_deref().unwrap_or(self)
    }

    /// Whether `hand` is one that the table's bid `call` shows: its
    /// high-card points are in the call's band ([`Situation::band`]), which
    /// any hand is when it shows none.
    fn shows(&self, call: Bid, hand: &HandValuation) -> bool {
        self.as_read().band(call, true).is_none_or(|(least, most)| self.aggression.may_count(hand.hcp, trump(call), least, most))
    }

    /// The fewest and the most high-card points of the hands with which the
    /// judgement makes `call`, a bid against the opponents, in the auction's
    /// deals ([`Situation::making_hands`], made again only if `deal_again`),
    /// if it is one of the bids weighed and there are any.  Only the
    /// high-card points are bounded: bounding the long-card or suit high
    /// card points too turns away hands that the judgement would bid with
    /// (a 6-point hand with a five-card suit, outside the long-card points of
    /// the hands in the deals), so that it passes where the table says that
    /// only 0–5 points pass.  Where the judgement may not pass, a game has no
    /// most; and over partner's forcing bid, of the bids below game, the last
    /// resort, that of the weakest hands in the deals has no least, and that
    /// of the strongest no most.  A pass shows nothing, and a slam, which
    /// places the contract, only its length, as does any contract placed
    /// after an ask, so they are answered without working out the deals.
    fn band(&self, call: Bid, deal_again: bool) -> Option<(u8, u8)> {
        if call == Bid::Pass || is_slam(call) || self.is_ask(call) || !self.calls.contains(&call) {
            return None;
        }
        // The hands that go past a game to a slam in its strain would have
        // bid the game too, so they take nothing from what it shows.
        let game = self.making_hands(call, false, deal_again);
        let mut least = game.iter().map(|hand| hand.hcp).min()?;
        let beyond = self.making_hands(call, true, deal_again);
        let mut most = beyond.iter().map(|hand| hand.hcp).max()?;
        let (any_least, any_most) = (HandValuation::MIN.hcp, HandValuation::MAX.hcp);
        if self.forced && !is_game(call) {
            // Every hand that comes to the last resort makes one of them, so
            // a hand weaker or stronger than any in the deals makes the bid
            // of the weakest or the strongest of them.
            let seats = &self.public().seats;
            if seats.iter().all(|seat| seat.hcp >= least) {
                least = any_least;
            }
            if seats.iter().all(|seat| seat.hcp <= most) {
                most = any_most;
            }
        } else if (!self.passable && is_game(call)) || call == Bid::Double {
            // A game that it bids with some hands it bids with any stronger
            // one too, and so a penalty double, since the more points we
            // hold, the fewer they have and the likelier their contract
            // fails.  (Their calls have shown strength, and the hands in the
            // deals that fit them are held to what is left.)  But where some
            // hands in the deals go past the game to a slam, a hand stronger
            // than those that stop in the game bids the slam too.
            let slams = is_game(call) && beyond.len() > game.len();
            most = if slams { game.iter().map(|hand| hand.hcp).max().unwrap_or(any_most) } else { any_most };
        }
        Some((least, most))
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
    fn probable(&self, call: Bid, deal_again: bool) -> Option<(u8, u8)> {
        let (least, most) = self.band(call, deal_again)?;
        let (mean, sd) = self.points_of(call, deal_again);
        let point = |x: f64| (x.round().clamp(0.0, 40.0) as u8).clamp(least, most);
        Some((point(mean - sd), point(mean + sd)))
    }

    /// The mean and the standard deviation of the high-card points of the
    /// hands with which the judgement makes `call` in the auction's deals,
    /// for a call that shows a band ([`Situation::band`]); for a game, with
    /// the hands that go past it to a slam in its strain.
    pub(crate) fn points(&self, call: Bid) -> Option<(f64, f64)> {
        self.band(call, true)?;
        Some(self.points_of(call, true))
    }

    /// [`Situation::points`] of a call that shows a band.
    fn points_of(&self, call: Bid, deal_again: bool) -> (f64, f64) {
        let (n, sum, squares) = self.making_hands(call, true, deal_again).iter().fold((0.0, 0.0, 0.0), |(n, sum, squares), seat| {
            let hcp = f64::from(seat.hcp);
            (n + 1.0, sum + hcp, squares + hcp * hcp)
        });
        let mean = sum / n;
        (mean, (squares / n - mean * mean).max(0.0).sqrt())
    }

    /// What a call of `call` probably shows: [`Situation::bounds`], but with
    /// the probable range of the hands' high-card points
    /// ([`Situation::probable`]) in place of their band.
    /// The deals are made again for a call that no hand in them makes only
    /// if `deal_again`.
    pub(crate) fn probable_bounds(&self, call: Bid, deal_again: bool) -> (HandValuation, HandValuation) {
        let (mut min, mut max) = self.length_bounds(call);
        if let Some((least, most)) = self.probable(call, deal_again) {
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
    ///
    /// Where it may ask, it asks if asking is the best
    /// of all it weighs, its rivals too ([`Situation::rivals`]); otherwise it
    /// decides among its own calls.
    fn decide(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Bid {
        if let Some(game) = self.cue_signoff() {
            return weighed.iter().find(|w| w.call == game).map_or(Bid::Pass, |signoff| {
                weighed.iter()
                    .filter(|w| (w.call == ASK || is_slam(w.call)) && w.score > signoff.score && allowed(w.call))
                    .max_by(|a, b| a.score.total_cmp(&b.score))
                    .map_or(Bid::Pass, |w| w.call)
            });
        }
        if let Some(ask) = self.ask.filter(|ask| self.decide_among(weighed, &allowed) == ask.bid) {
            return ask.bid;
        }
        let own: Vec<Weighed> = weighed.iter().filter(|w| self.own(w.call)).cloned().collect();
        self.decide_among(&own, allowed)
    }

    /// Whether `call` is one that the judgement may make here other than its
    /// ask: one of its calls, not a rival.
    fn own(&self, call: Bid) -> bool {
        !self.is_ask(call) && !self.rivals.contains(&call)
    }

    /// [`Situation::decide`] among `weighed`, whatever they are.
    fn decide_among(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Bid {
        let places = |call: Bid| is_game(call) || is_slam(call) || self.is_ask(call);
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
        let bids = || weighed.iter().filter(|w| w.call != Bid::Pass && w.call != Bid::Double && !is_slam(w.call) && self.own(w.call));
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
        let hand = &Hand::from(hand.cards);
        // An invitation is answered by the rule that it was made under.
        let best = match self.invited() {
            _ if self.calls.len() == 1 => self.calls[0],
            Some(i) if i.accepts(hand, self.aggression) && self.calls.contains(&i.game) => i.game,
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
        self.with_partners(hand, |partners| {
            Part::ALL
                .into_iter()
                .filter_map(|part| {
                    let instead = self.choose(&self.weigh_over(hand, partners, Some(part), &mut worked), &hand.values);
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
    /// The deals are made again for a call that no hand in them makes only
    /// if `deal_again`.  It shows too what the convention that it is weighed
    /// by asks ([`Situation::needs_of`]).
    pub(crate) fn bounds(&self, call: Bid, deal_again: bool) -> (HandValuation, HandValuation) {
        let (mut min, mut max) = self.length_bounds(call);
        if let Some((least, most)) = self.band(call, deal_again) {
            (min.hcp, max.hcp) = (least, most);
        }
        if let Some((least, most)) = self.needs_of(call) {
            (min, max) = (min.max(least), max.min(most));
        }
        (min, max)
    }

    /// What `call` shows by its length: a bid against the opponents in a
    /// suit, six cards or enough for eight with partner's fewest.
    fn length_bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let mut min = HandValuation::MIN;
        if let (Kind::Compete, Bid::Suit(_, suit), false) = (&self.kind, call, self.is_ask(call)) {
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

impl Situation {
    /// Our side's scores of the opponents' `contract`, which passing leaves,
    /// with their chances, from the chances that they take at least each number
    /// of tricks from none: its overtricks do not count, since the opponents
    /// would show the strength that takes them by bidding on, and the judgement
    /// weighs again when they do.  It counts `times` over, as doubled or
    /// redoubled, and is scored by the opponents' vulnerability.
    fn passed_outcomes(&self, contract: Bid, times: i32, at_least: &[f64]) -> Outcomes {
        let (level, strain) = (contract.level().unwrap(), trump(contract));
        outcomes(at_least, |tricks| -score_times(self.they_are_vulnerable, level, strain, times, tricks.min(level + 6)))
    }

    /// Our side's scores of our `contract`, with their chances, from the
    /// chances that we take at least each number of tricks from none: doubled
    /// when it fails, if it is a game and `doubling`, since opponents who have
    /// shown strength double a game that they expect to beat, and a contract
    /// below game is doubled for takeout.  It is scored by our vulnerability.
    fn competing_outcomes(&self, contract: Bid, doubling: bool, at_least: &[f64]) -> Outcomes {
        let (level, strain) = (contract.level().unwrap(), trump(contract));
        let doubled = doubling && level + 6 >= game_tricks(strain);
        outcomes(at_least, |tricks| score(self.we_are_vulnerable, level, strain, doubled && tricks < level + 6, tricks))
    }
}

/// The chance that `contract` makes, of `outcomes`.
fn made(outcomes: &[(f64, i32)], contract: Bid) -> f64 {
    let need = contract.level().unwrap() + 6;
    outcomes[need..].iter().map(|(p, _)| p).sum()
}

mod defence;
pub(crate) use defence::explanation as defence_explanation;
mod invites;
pub(crate) use invites::Invitation;

pub(crate) mod asking;

#[cfg(test)]
mod tests;
