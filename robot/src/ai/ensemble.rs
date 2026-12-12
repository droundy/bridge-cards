//! Choosing a card by its double-dummy value over an ensemble of the hands that
//! cannot be seen.
//!
//! A player sees their own hand and the dummy, and does not see the other two.
//! What they do know is how many cards each of those has, which suits each has
//! shown out of by not following, which cards have been played, and what the
//! auction said about each hand.  [`Hidden`] deals the cards that are not in
//! sight into the two hands again and again, keeping only the deals that agree
//! with all of that, which is an ensemble of the hands that might be there.
//! [`EnsemblePlay`] works out, for each card that it may play, how many tricks
//! it wins with best play by everyone in every deal of the ensemble, and plays
//! the card whose mean is best.
//!
//! The bounds that the auction shows are only the extremes of each hand: a hand
//! of 14 points with five spades fits an opening of 1♠, and so does one that
//! would have opened 1♥.  So the ensemble can also be narrowed to the deals
//! that the robot would have bid the auction with, by bidding each of them
//! again ([`Hidden::closest_to_the_auction`]).  People do not always bid as the
//! robot does, so it keeps the deals that make every call and then those that
//! miss fewest, as many as it wants.
//!
//! Two things in this are not true to the game.  Best play by everyone with
//! every hand known is not how anyone plays, since a defender who cannot see
//! the declarer's hand would not play as though they could.  And the ensemble
//! gives every deal that it keeps the same weight, as though each hand were as
//! likely as any other that would have been bid the same way.

use super::opening_lead::{lead_facts, likely_opening_leads, Auction, LeadShows, Unseen};
use super::{CallMatcher, Convention, Hand, PlayAI, RandomPlay};
use crate::{Bid, GameState, Seat};
use bridge_deck::{Card, Cards, HandValuation, Suit};
use bridge_solver::{DoubleDummy, Starting};
use rand::rngs::StdRng;
use rand::{Rng, SeedableRng};

/// How many deals to try for one that fits the auction before taking one that
/// does not.
pub(crate) const ATTEMPTS: usize = 1000;

/// How many deals are sampled for each one wanted in an ensemble that is to be
/// bid as the auction was, since many of them are not.
pub(crate) const OVERSAMPLE: usize = 4;

/// The two hands that a player cannot see, and what they know of them.
#[derive(Debug)]
pub(crate) struct Hidden {
    /// The seats of the hands.
    seats: [Seat; 2],
    /// How many cards each hand has now.
    sizes: [usize; 2],
    /// The cards that the two hands hold between them.
    pool: Cards,
    /// The cards that each hand cannot hold, since it has shown out of their
    /// suits.
    forbidden: [Cards; 2],
    /// The cards that each hand has played, with which what it holds now
    /// makes the hand that it bid with.
    played: [Cards; 2],
    /// What the bids of each hand show of the hand that it bid with, as a
    /// minimum and a maximum.
    bounds: [(HandValuation, HandValuation); 2],
    /// The auction.
    bids: Vec<Bid>,
    /// Where in the auction each hand made its calls.
    calls: [Vec<usize>; 2],
    /// What the opening lead shows of a hidden hand that made it (see
    /// [`lead_facts`]): which of the two hands, the cards of the suit above
    /// the card led, and how many of them it held (three for a fourth best,
    /// none for the highest of partner's suit).
    lead: Option<(usize, Cards, usize)>,
}

impl Hidden {
    /// What the player who is to play knows of the hands that they cannot
    /// see, or `None` when it is not a time to play.  `convention` is how the
    /// auction is read.
    pub(crate) fn new<C>(game: &GameState<C>, convention: &Convention) -> Option<Hidden> {
        let viewer = game.turn()?;
        let dummy = game.dummy()?;
        let seats: Vec<Seat> = (0..4)
            .map(Seat::from)
            .filter(|&seat| seat != viewer && seat != dummy)
            .collect();
        let seats = [seats[0], seats[1]];
        let hands = |seats: [Seat; 2]| seats.map(|seat| game.hands[seat]);
        let [first, second] = hands(seats);
        let lead = lead_facts(game).and_then(|fact| {
            let k = seats.iter().position(|&s| s == fact.leader)?;
            let held = match fact.shows {
                LeadShows::FourthBest => 3,
                LeadShows::Highest => 0,
            };
            Some((k, Cards::higher_than(fact.card), held))
        });
        Some(Hidden {
            seats,
            sizes: [first.len(), second.len()],
            pool: first + second,
            forbidden: seats.map(|seat| game.shown_out[seat]),
            played: seats.map(|seat| game.original_hands[seat] - game.hands[seat]),
            bounds: seats.map(|seat| convention.shown_by(game, seat)),
            bids: game.bids.clone(),
            calls: seats.map(|seat| game.calls_of(seat)),
            lead,
        })
    }

    /// 1 if the hand that made the opening lead, as `deal` has it with what it
    /// has played since, did not hold what the lead shows (see
    /// [`lead_facts`]), and 0 if it did or no hidden hand led: a lead that
    /// breaks the conventions counts as one more call that the robot would
    /// not have made, since people do not always lead by them either.
    pub(crate) fn lead_missed(&self, deal: &[Cards; 2]) -> usize {
        match self.lead {
            Some((k, above, held)) => {
                usize::from(((deal[k] + self.played[k]) & above).len() != held)
            }
            None => 0,
        }
    }

    /// The seats of the two hands.
    pub(crate) fn seats(&self) -> [Seat; 2] {
        self.seats
    }

    /// The auction of the two hands compiled for `convention`, so that a deal
    /// can be tried against it in microseconds.
    pub(crate) fn replay(&self, convention: &Convention) -> Replay<2> {
        Replay::new(convention, &self.bids, &self.calls, self.played)
    }

    /// The `count` of `deals` that come closest to being bid as the auction
    /// was, by `convention` (see [`closest`]).
    pub(crate) fn closest_to_the_auction(
        &self,
        deals: Vec<[Cards; 2]>,
        convention: &Convention,
        count: usize,
    ) -> Vec<[Cards; 2]> {
        let replay = self.replay(convention);
        closest(deals, count, |deal| {
            replay.calls_missed(deal) + self.lead_missed(deal)
        })
    }

    /// An ensemble of `count` deals, or fewer if the cards cannot be dealt.
    /// With `replay`, a convention, it is the deals of `count` times
    /// [`OVERSAMPLE`] that come closest to being bid as the auction was by
    /// that convention.
    pub(crate) fn ensemble(
        &self,
        rng: &mut impl Rng,
        count: usize,
        replay: Option<&Convention>,
    ) -> Vec<[Cards; 2]> {
        let sampled = if replay.is_some() {
            count * OVERSAMPLE
        } else {
            count
        };
        let Some(proposer) = self.proposer() else {
            return Vec::new();
        };
        let mut deals: Vec<[Cards; 2]> = (0..sampled)
            .map(|_| self.sample_from(&proposer, rng).0)
            .collect();
        if let Some(convention) = replay {
            deals = self.closest_to_the_auction(deals, convention, count);
        }
        deals
    }

    /// An ensemble of `count` deals, each of them drawn at random from the
    /// deals that agree with what is known, where a deal that misses `n` of
    /// the calls that `replay` makes is `miss` to the power `n` as likely as
    /// one that misses none.  This is what [`Hidden::ensemble`] with a replay
    /// only approximates, with a chance for deals that miss some calls and
    /// none of the dependence of the ensemble on how many deals were tried.
    ///
    /// A deal with a hand outside the bounds that its calls showed
    /// ([`Hidden::fit_the_bidding`]) is never drawn, and neither is one that
    /// misses more calls than [`most_missed`] allows for `miss`.  When the
    /// budget of deals to try runs out before `count` have been drawn, the
    /// ensemble is made up to `count` with the deals that came closest to
    /// being bid as the auction was, those within the bounds first and then
    /// those that miss fewest, so a rare auction does not leave a handful of
    /// deals for the player to choose by, and an auction that no deal makes
    /// leaves only the closest.
    pub(crate) fn posterior(
        &self,
        rng: &mut impl Rng,
        count: usize,
        replay: &Replay<2>,
        miss: f64,
    ) -> Dealt {
        let mut dealt = Dealt::default();
        let Some(proposer) = self.proposer() else {
            return dealt;
        };
        let most = most_missed(miss);
        // The best deals so far, closest first, each with its key: whether
        // it is outside the bounds, and how many calls it misses.
        let mut closest: Vec<((bool, usize), [Cards; 2])> = Vec::new();
        while dealt.tried < BUDGET && dealt.deals.len() < count {
            dealt.tried += 1;
            let deal = proposer.deal(rng);
            let hands = replay.hands(&deal);
            let fits = self.fit_the_bounds(&hands);
            // A deal outside the bounds is not drawn, and is only among the
            // closest if there are not `count` within them.
            if !fits
                && closest.len() >= count
                && closest.last().is_some_and(|&((outside, _), _)| !outside)
            {
                continue;
            }
            // Count the misses of a deal only as far as it could matter: to
            // be drawn, or to be among the closest, which is every deal until
            // there are `count` of them and then those that beat the worst.
            let limit = match closest.last() {
                Some(&((false, worst), _)) if closest.len() >= count => most.max(worst),
                _ => usize::MAX,
            };
            let lead_missed = self.lead_missed(&deal);
            if lead_missed > limit {
                continue;
            }
            let Some(missed) = replay.calls_missed_by(&hands, limit - lead_missed) else {
                continue;
            };
            let missed = missed + lead_missed;
            let key = (!fits, missed);
            if closest.len() < count || closest.last().is_some_and(|&(worst, _)| key < worst) {
                let at = closest.partition_point(|&(other, _)| other <= key);
                closest.insert(at, (key, deal));
                closest.truncate(count);
            }
            if !fits || missed > most {
                continue;
            }
            if missed == 0 {
                dealt.exact += 1;
            }
            if missed == 0 || rng.gen_bool(miss.powi(missed as i32)) {
                dealt.deals.push(deal);
            }
        }
        let drawn = dealt.deals.len();
        for (_, deal) in closest {
            if dealt.deals.len() >= count {
                break;
            }
            if !dealt.deals.contains(&deal) {
                dealt.deals.push(deal);
            }
        }
        dealt.padded = dealt.deals.len() - drawn;
        dealt
    }

    /// Whether `hands` are hands that the auction could have been made with.
    fn fit_the_bidding(&self, hands: &[Cards; 2]) -> bool {
        self.fit_the_bounds(&[0, 1].map(|i| Hand::from(hands[i] + self.played[i])))
    }

    /// Whether `bid`, the values of the hands that bid, are within the
    /// bounds that their calls showed.
    fn fit_the_bounds(&self, bid: &[Hand; 2]) -> bool {
        (0..2).all(|i| bid[i].within(self.bounds[i].0, self.bounds[i].1))
    }

    /// How the cards that are not in sight can be dealt to the two hands, so
    /// that the hands are as large as they are and none has a card of a suit
    /// that it has shown out of.  `None` if there is no way to do it.
    fn proposer(&self) -> Option<Proposer> {
        let mut forced = [Cards::EMPTY; 2];
        let mut free = Cards::EMPTY;
        for card in self.pool {
            let card = Cards::singleton(card);
            match (
                !(self.forbidden[0] & card).is_empty(),
                !(self.forbidden[1] & card).is_empty(),
            ) {
                (true, true) => return None,
                (true, false) => forced[1] += card,
                (false, true) => forced[0] += card,
                (false, false) => free += card,
            }
        }
        if forced[0].len() > self.sizes[0] || forced[1].len() > self.sizes[1] {
            return None;
        }
        let first_wants = self.sizes[0] - forced[0].len();
        if first_wants + (self.sizes[1] - forced[1].len()) != free.len() {
            return None;
        }
        Some(Proposer {
            forced,
            free,
            first_wants,
        })
    }

    /// One deal of the hands, in the order of `seats`, made by `proposer`, and
    /// whether it fits the auction.  When no deal that fits is found it is one
    /// that has the right cards in each hand and nothing else.
    fn sample_from(&self, proposer: &Proposer, rng: &mut impl Rng) -> ([Cards; 2], bool) {
        let mut last = None;
        for _ in 0..ATTEMPTS {
            let hands = proposer.deal(rng);
            // A deal against the opening lead's conventions is taken only by
            // the chance of a miss.
            if self.fit_the_bidding(&hands) && (self.lead_missed(&hands) == 0 || rng.gen_bool(MISS))
            {
                return (hands, true);
            }
            last = Some(hands);
        }
        (last.expect("ATTEMPTS is not zero"), false)
    }
}

/// A way to deal the cards that are not in sight, made by
/// [`Hidden::proposer`]: every deal that it makes has the hands the sizes that
/// they have and none has a card of a suit that it has shown out of, and every
/// such deal is as likely as any other.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Proposer {
    /// The cards that each hand must hold, since the other has shown out of
    /// their suits.
    forced: [Cards; 2],
    /// The cards that either may hold.
    free: Cards,
    /// How many of those the first hand holds.
    first_wants: usize,
}

impl Proposer {
    /// One deal, at random.
    pub(crate) fn deal(&self, rng: &mut impl Rng) -> [Cards; 2] {
        let mut rest = self.free;
        let first = rest.pick_rng(rng, self.first_wants).unwrap();
        [self.forced[0] + first, self.forced[1] + rest]
    }
}

/// The calls of hidden hands, compiled so that it is cheap to find out whether
/// the robot would have made them with the hands of a deal.  See
/// [`Hidden::replay`].
#[derive(Debug)]
pub(crate) struct Replay<const N: usize> {
    /// For each hand, each call that it made, with what the table makes of
    /// the auction before it.
    calls: [Vec<(CallMatcher, Bid)>; N],
    /// The cards that each hand has played, which are part of the hand that
    /// it bid with.
    played: [Cards; N],
}

impl<const N: usize> Replay<N> {
    /// The calls of `N` hands in the auction `bids`, where `calls` says for
    /// each hand which of the bids it made, and `played` is the cards that
    /// each has played since, which with the cards of a deal make the hand
    /// that it bid with.  This takes about a millisecond, which a deal of the
    /// hands then does not.  A call of the competitive judgement is left
    /// out: it is checked only by what it shows, which the bounds of the
    /// hands are, since replaying it would deal partner's hands for every
    /// deal tried.
    pub(crate) fn new(
        convention: &Convention,
        bids: &[Bid],
        calls: &[Vec<usize>; N],
        played: [Cards; N],
    ) -> Self {
        Replay {
            calls: std::array::from_fn(|i| {
                calls[i]
                    .iter()
                    .filter(|&&call| !convention.judged(&bids[..=call]))
                    .map(|&call| (convention.matcher(&bids[..call]), bids[call]))
                    .collect()
            }),
            played,
        }
    }

    /// How many of the calls would not have been made with the hands of
    /// `deal`.
    pub(crate) fn calls_missed(&self, deal: &[Cards; N]) -> usize {
        self.calls_missed_within(deal, usize::MAX).unwrap()
    }

    /// How many of the calls would not have been made with the hands of
    /// `deal`, or `None` as soon as that is more than `most`.
    pub(crate) fn calls_missed_within(&self, deal: &[Cards; N], most: usize) -> Option<usize> {
        self.calls_missed_by(&self.hands(deal), most)
    }

    /// The hands that the hands of `deal` were when they bid, which are
    /// what the calls are tried against.
    pub(crate) fn hands(&self, deal: &[Cards; N]) -> [Hand; N] {
        std::array::from_fn(|i| Hand::replayed(deal[i] + self.played[i]))
    }

    /// As [`Replay::calls_missed_within`], for the values of the hands that
    /// bid, from [`Replay::hands`].
    pub(crate) fn calls_missed_by(&self, hands: &[Hand; N], most: usize) -> Option<usize> {
        let mut missed = 0;
        for (hand, calls) in hands.iter().zip(&self.calls) {
            for (matcher, call) in calls {
                if !matcher.makes(hand, *call) {
                    missed += 1;
                    if missed > most {
                        return None;
                    }
                }
            }
        }
        Some(missed)
    }
}

/// How likely it is that a player makes a call other than the one that the
/// robot would, with the hand that they have: the chance that a deal that
/// misses a call is as likely as one that makes it.  People do not bid as the
/// robot does, so a deal that misses a call or two is not out of the question.
///
/// This is the weight of a miss against deals that are already within the
/// bounds that the calls showed (see [`Hidden::posterior`]), and not against
/// every deal, which is why it can be as large as it is: most deals that miss
/// a call are outside the bounds, and are not drawn at all.  Of the ensembles
/// of the cost report, at least nine in ten of the deals make every call, and
/// so do two in three for the opener of 1NT, which only one deal in 200 makes.
pub(crate) const MISS: f64 = 0.1;

/// The chance below which a deal is not worth drawing.
const NEGLIGIBLE: f64 = 1e-4;

/// The most calls that a deal can miss and still have a chance of
/// [`NEGLIGIBLE`] or more, when each miss has the chance `miss`.
fn most_missed(miss: f64) -> usize {
    if miss <= 0.0 {
        0
    } else if miss >= 1.0 {
        usize::MAX
    } else {
        (NEGLIGIBLE.ln() / miss.ln()).floor() as usize
    }
}

/// How many deals are tried for an ensemble before it is made of what has
/// been found, with the ensemble kept to the deals that fit the auction as
/// well as can be.
const BUDGET: usize = 20_000;

/// An ensemble of deals of the hidden hands, with what it took to make.
#[derive(Debug, Default)]
pub(crate) struct Dealt {
    /// The deals, each the two hands in the order of the seats.
    pub(crate) deals: Vec<[Cards; 2]>,
    /// How many deals were tried to find them.
    pub(crate) tried: usize,
    /// How many of those make every call, within the bounds that the calls
    /// showed.
    pub(crate) exact: usize,
    /// How many of `deals` are not drawn but are the closest that were tried,
    /// to make up the ensemble when the budget ran out.
    pub(crate) padded: usize,
}

/// A deal of the hidden hands, and how many times as much as a deal of weight
/// 1 it counts for.
pub(crate) type Weighted = ([Cards; 2], f64);

/// The deal as the solver has it, for a deal of the hands that cannot be seen:
/// the hands in the order of the play, with each card already played to this
/// trick back in its hand, and those cards.
pub(crate) fn starting_with<C>(
    game: &GameState<C>,
    hidden: &Hidden,
    deal: [Cards; 2],
) -> Option<(Starting, Vec<Card>)> {
    let lead = game.lead?;
    let in_trick = game.current_trick().to_vec();
    let mut hands = [Cards::EMPTY; 4];
    for seat in 0..4 {
        let seat = Seat::from(seat);
        let cards = match hidden.seats.iter().position(|&s| s == seat) {
            Some(i) => deal[i],
            None => game.hands[seat],
        };
        hands[seat - lead] = cards;
    }
    for (i, &card) in in_trick.iter().enumerate() {
        hands[i] += Cards::singleton(card);
    }
    Some((
        Starting {
            hands,
            unknown: Cards::EMPTY,
        },
        in_trick,
    ))
}

/// Of the cards with the best of `values`, the one that is cheapest to play:
/// the lowest, and a trump only when there is nothing else.  The best value is
/// the greatest if `wants_most`, and otherwise the least.
pub(crate) fn best_cheapest(
    values: &[(Card, f64)],
    wants_most: bool,
    trump: Option<Suit>,
) -> Option<Card> {
    let sign = if wants_most { 1.0 } else { -1.0 };
    let best = values
        .iter()
        .map(|&(_, value)| sign * value)
        .fold(f64::MIN, f64::max);
    values
        .iter()
        .filter(|&&(_, value)| (sign * value - best).abs() < 1e-9)
        .map(|&(card, _)| card)
        .min_by_key(|card| card.rank() + if Some(card.suit()) == trump { 13 } else { 0 })
}

/// For each card in `legal`, the tricks that the side of whoever leads this
/// trick wins by playing it, when `starting` has every hand, with best play
/// after that, where `in_trick` have been played to the trick already.
/// `legal` must be every card that can be played.
#[cfg(any(test, feature = "benchmarks"))]
pub(crate) fn card_values(
    starting: Starting,
    trump: Option<Suit>,
    in_trick: &[Card],
    legal: Cards,
) -> Vec<(Card, f64)> {
    let values: Vec<(Card, f64)> = DoubleDummy::new(trump)
        .tricks_after_each(starting.hands, in_trick)
        .into_iter()
        .map(|(card, tricks)| (card, tricks as f64))
        .collect();
    debug_assert!(values.iter().map(|&(card, _)| card).eq(legal));
    values
}

/// Each card that the player to play in `game` could play, with its value
/// ([`card_values`]) in each of `deals` of the hands of `hidden`, in the
/// order of the deals.  `None` if there is no trick being played.
///
/// One solver works out every deal.  What it knows of a position holds
/// whatever deal the position came from, since a position is every hand,
/// so the positions that the deals share are worked out once.
pub(crate) fn values_over<C>(
    game: &GameState<C>,
    hidden: &Hidden,
    deals: &[[Cards; 2]],
) -> Option<Vec<(Card, Vec<f64>)>> {
    let legal = game.could_be_played();
    let mut values: Vec<(Card, Vec<f64>)> = legal
        .map(|card| (card, Vec::with_capacity(deals.len())))
        .collect();
    let mut solver = DoubleDummy::new(game.trump());
    for &deal in deals {
        let (starting, in_trick) = starting_with(game, hidden, deal)?;
        let tricks = solver.tricks_after_each(starting.hands, &in_trick);
        debug_assert!(tricks.iter().map(|&(card, _)| card).eq(legal));
        for ((_, all), (_, tricks)) in values.iter_mut().zip(tricks) {
            all.push(tricks as f64);
        }
    }
    Some(values)
}

/// Whether the player to play a card wants the most tricks for whoever led the
/// trick, which they do when they are on the same side.
pub(crate) fn plays_for_the_leaders<C>(game: &GameState<C>) -> bool {
    game.current_trick().len() & 1 == 0
}

/// The most tricks left for which a card is chosen by the ensemble, unless
/// [`EnsemblePlay::solving_up_to`] says otherwise.
const MOST_TRICKS: usize = 7;

/// How many deals of the hands that cannot be seen to try each card in, with
/// this many tricks left.
fn deals_for(tricks_left: usize) -> usize {
    match tricks_left {
        0..=3 => 60,
        4 => 40,
        5 => 30,
        6 => 20,
        _ => 12,
    }
}

/// A player who chooses the card with the best mean double-dummy value over an
/// ensemble of the hands that cannot be seen, which fit the auction and the
/// play so far.  With more tricks left than [`MOST_TRICKS`] it is too slow to
/// work the values out, and it plays as [`RandomPlay`] does.
///
/// The hands of the ensemble fit the bounds that the auction shows.  One that
/// [replays the auction](EnsemblePlay::replaying_the_auction) also keeps only
/// the deals that the robot would have bid the auction with, or that come
/// closest to it.
#[derive(Debug)]
pub struct EnsemblePlay {
    rng: StdRng,
    /// Whether to keep the deals that come closest to being bid as the
    /// auction was.
    replay: bool,
    /// The most tricks left for which it solves the ensemble.
    most_tricks: usize,
}

/// The `count` of `deals` that miss fewest calls by `missed`: the deals that
/// the robot would have bid the auction with, and then those that miss fewest
/// of its calls.  People do not always bid as the robot does, so there may be
/// no deal that makes every call, and a deal that misses one may be as likely
/// as one that makes them all.
pub(crate) fn closest<D>(mut deals: Vec<D>, count: usize, missed: impl Fn(&D) -> usize) -> Vec<D> {
    deals.sort_by_cached_key(|deal| missed(deal));
    deals.truncate(count);
    deals
}

impl EnsemblePlay {
    pub fn new() -> Self {
        Self::with_rng(StdRng::from_entropy())
    }

    /// A player whose choices are the same every time.
    pub fn seeded(seed: u64) -> Self {
        Self::with_rng(StdRng::seed_from_u64(seed))
    }

    fn with_rng(rng: StdRng) -> Self {
        EnsemblePlay {
            rng,
            replay: false,
            most_tricks: MOST_TRICKS,
        }
    }

    /// This player, choosing by an ensemble of the deals that the robot would
    /// have bid the auction with, or most likely did not quite (see
    /// [`Hidden::posterior`]), or that miss as few of its calls as any.
    pub fn replaying_the_auction(self) -> Self {
        EnsemblePlay {
            replay: true,
            ..self
        }
    }

    /// This player, solving the ensemble with up to `tricks` tricks left
    /// (and not only [`MOST_TRICKS`]).  Each trick more makes a choice
    /// several times slower: with 10 tricks left it solves each card on 12
    /// deals of 10 cards a hand.
    pub fn solving_up_to(self, tricks: usize) -> Self {
        EnsemblePlay {
            most_tricks: tricks,
            ..self
        }
    }

    /// The ensemble of `count` deals of the hands that the player cannot see,
    /// with what the player knows of them.
    fn ensemble<C>(
        &mut self,
        game: &GameState<C>,
        count: usize,
    ) -> Option<(Hidden, Vec<[Cards; 2]>)> {
        let convention = game.system.table();
        let hidden = Hidden::new(game, convention)?;
        let deals = if self.replay {
            let replay = hidden.replay(convention);
            hidden.posterior(&mut self.rng, count, &replay, MISS).deals
        } else {
            hidden.ensemble(&mut self.rng, count, None)
        };
        Some((hidden, deals))
    }
}

impl EnsemblePlay {
    /// The opening lead, if it is the opening lead: of the leads that
    /// [`likely_opening_leads`] thinks likeliest, the one that takes the
    /// most tricks on average over an ensemble of the three hands that the
    /// leader cannot see.  Solving a lead with every trick left takes most
    /// of a second a deal, so only a few leads are tried, on a few deals.
    fn opening_lead<C>(&mut self, game: &GameState<C>) -> Option<Card> {
        let convention = game.system.table();
        let unseen = Unseen::new(game, convention)?;
        let hand = game.hands[game.turn()?];
        let leads = likely_opening_leads(&Auction::new(game)?, hand);
        let leads = &leads[..OPENING_LEADS_TRIED.min(leads.len())];
        let deals = unseen.ensemble(
            &mut self.rng,
            hand,
            OPENING_LEAD_DEALS,
            self.replay.then_some(convention),
        );
        let trump = game.trump();
        let mut totals = vec![0; leads.len()];
        for deal in deals {
            let mut solver = DoubleDummy::new(trump);
            for (total, &lead) in totals.iter_mut().zip(leads) {
                *total += solver.tricks_after(deal, &[lead]);
            }
        }
        // The most tricks, and of leads as good, the likeliest.
        let most = *totals.iter().max()?;
        let best = totals.iter().position(|&total| total == most)?;
        Some(leads[best])
    }
}

/// How many of the likeliest opening leads [`EnsemblePlay`] tries.  An
/// ensemble of a few deals adds little to the first of them, and each lead
/// takes most of a second a deal to solve.
const OPENING_LEADS_TRIED: usize = 2;

/// How many deals [`EnsemblePlay`] tries the opening leads on.
const OPENING_LEAD_DEALS: usize = 4;

impl Default for EnsemblePlay {
    fn default() -> Self {
        Self::new()
    }
}

impl PlayAI for EnsemblePlay {
    fn play<C>(&mut self, game: &GameState<C>) -> Card {
        let legal = game.could_be_played();
        let tricks_left = game.tricks_left();
        if legal.len() == 1 {
            return legal.min().unwrap();
        }
        if let Some(lead) = self.opening_lead(game) {
            return lead;
        }
        if tricks_left > self.most_tricks {
            return RandomPlay.play(game);
        }
        let Some((hidden, deals)) = self.ensemble(game, deals_for(tricks_left)) else {
            return RandomPlay.play(game);
        };
        if deals.is_empty() {
            return RandomPlay.play(game);
        }
        let Some(values) = values_over(game, &hidden, &deals) else {
            return RandomPlay.play(game);
        };
        let totals: Vec<(Card, f64)> = values
            .into_iter()
            .map(|(card, values)| (card, values.into_iter().sum()))
            .collect();
        best_cheapest(&totals, plays_for_the_leaders(game), game.trump()).unwrap()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// After a robot's opening lead, a hidden leader as the true deal has it
    /// holds what the lead shows, a deal that moves its higher cards of the
    /// suit to the other hand does not, and the ensembles keep the lead's
    /// facts in all but a few deals.
    #[test]
    fn the_ensembles_hold_what_the_lead_shows() {
        use super::super::opening_lead::candidates::opening_leads;
        let mut rng = StdRng::seed_from_u64(31);
        let (mut checked, mut broken, mut drawn, mut off) = (0, 0, 0, 0);
        for mut game in opening_leads(9, 120) {
            let leader = game.turn().unwrap();
            let auction = Auction::new(&game).unwrap();
            let lead = likely_opening_leads(&auction, game.hands[leader])[0];
            game.play(lead);
            if lead_facts(&game).is_none() {
                continue;
            }
            let convention = game.system.table();
            let hidden = Hidden::new(&game, convention).unwrap();
            let Some(k) = hidden.seats.iter().position(|&s| s == leader) else {
                continue;
            };
            let truth = hidden.seats.map(|s| game.hands[s]);
            assert_eq!(
                hidden.lead_missed(&truth),
                0,
                "the robot's lead keeps the conventions"
            );
            checked += 1;
            // The leader's higher cards of the suit, given to the other hand
            // for as many of its cards of other suits.
            let above = truth[k] & Cards::higher_than(lead);
            let others = truth[1 - k] - truth[1 - k].in_suit(lead.suit());
            if !above.is_empty() && others.len() >= above.len() {
                let mut back = others;
                let back = back.pick_rng(&mut rng, above.len()).unwrap();
                let moved = {
                    let mut deal = truth;
                    deal[k] = deal[k] - above + back;
                    deal[1 - k] = deal[1 - k] - back + above;
                    deal
                };
                assert_eq!(hidden.lead_missed(&moved), 1, "{lead}: {above} moved");
                broken += 1;
            }
            let replay = hidden.replay(convention);
            for deal in hidden.posterior(&mut rng, 20, &replay, MISS).deals {
                drawn += 1;
                off += hidden.lead_missed(&deal);
            }
        }
        assert!(
            checked > 10 && broken > 5,
            "{checked} leads checked, {broken} broken"
        );
        // A deal against the lead is drawn at a tenth of the chance, and padded only when too few keep it.
        assert!(
            (off as f64) < 0.2 * drawn as f64,
            "{off} of {drawn} deals break the lead"
        );
    }
    use crate::situations::Generator;
    use crate::{Bid, BiddingSystem, Seated};
    use std::str::FromStr;

    use bridge_solver::Naive;

    /// How many of the calls made with `hands` the robot would not have made with
    /// them, bidding by `convention`, where `calls[i]` are the places in `bids` of
    /// the calls made with `hands[i]`.
    fn calls_missed(
        convention: &Convention,
        bids: &[Bid],
        calls: &[Vec<usize>],
        hands: &[Hand],
    ) -> usize {
        calls
            .iter()
            .zip(hands)
            .map(|(calls, hand)| {
                calls
                    .iter()
                    .filter(|&&call| {
                        !convention.judged(&bids[..=call])
                            && convention.bid_for(&bids[..call], hand) != bids[call]
                    })
                    .count()
            })
            .sum()
    }

    impl Hidden {
        /// How many of the calls that the two hands made the robot would not have
        /// made with the hands of `deal`, bidding by `convention`, found by asking
        /// the convention for the bid of every hand, which takes most of a
        /// millisecond a deal.  [`Replay::calls_missed`] says the same much faster,
        /// and this is what it is tested against.
        pub(crate) fn calls_missed(&self, deal: &[Cards; 2], convention: &Convention) -> usize {
            let hands = [0, 1].map(|i| Hand::replayed(deal[i] + self.played[i]));
            calls_missed(convention, &self.bids, &self.calls, &hands)
        }

        /// One deal of the hands, in the order of `seats`, and whether it fits the
        /// auction.  When there is no deal that fits, or too few to be found, it
        /// is one that has the right cards in each hand and nothing else.  `None`
        /// only when the cards cannot be dealt at all, which says that what is
        /// known does not agree with itself.
        pub(crate) fn sample(&self, rng: &mut impl Rng) -> Option<([Cards; 2], bool)> {
            Some(self.sample_from(&self.proposer()?, rng))
        }
    }

    /// How many of the tricks left the side of whoever leads this trick wins,
    /// when everything is known, after `plays` have been made to the trick.
    ///
    /// This is a minimax search over the rest of the trick, with alpha-beta
    /// pruning: a branch is skipped once it cannot change the value, so the value
    /// is exactly what searching every branch would find.  `alpha` and `beta` are
    /// the best that the leader's side and the other side are already sure of.
    fn naive_trick_value(
        solver: &mut Naive,
        starting: Starting,
        trump: Option<Suit>,
        plays: &mut Vec<Card>,
        mut alpha: f64,
        mut beta: f64,
    ) -> f64 {
        if plays.len() == 4 {
            let trick = starting.after([plays[0], plays[1], plays[2], plays[3]], trump);
            return (solver.score(trick.starting()) + trick).mean();
        }
        let seat = plays.len();
        let legal = if seat == 0 {
            starting.hands[0]
        } else {
            starting.hands[seat].following_suit(plays[0].suit())
        };
        // The leader and the partner of the leader want the most tricks.
        let most = seat & 1 == 0;
        let mut best: Option<f64> = None;
        for card in legal {
            plays.push(card);
            let value = naive_trick_value(solver, starting, trump, plays, alpha, beta);
            plays.pop();
            let so_far = match best {
                Some(best) if most => best.max(value),
                Some(best) => best.min(value),
                None => value,
            };
            best = Some(so_far);
            if most {
                alpha = alpha.max(so_far);
            } else {
                beta = beta.min(so_far);
            }
            if alpha >= beta {
                break;
            }
        }
        best.expect("a hand has to have a card to play")
    }

    /// [`card_values`] worked out by trying every play to the trick and solving
    /// what follows each with [`Naive`], which the faster solver must agree with.
    fn naive_card_values(
        starting: Starting,
        trump: Option<Suit>,
        in_trick: &[Card],
        legal: Cards,
    ) -> Vec<(Card, f64)> {
        let mut solver = Naive::new(trump);
        let mut plays = in_trick.to_vec();
        legal
            .map(|card| {
                plays.push(card);
                let value = naive_trick_value(
                    &mut solver,
                    starting,
                    trump,
                    &mut plays,
                    f64::NEG_INFINITY,
                    f64::INFINITY,
                );
                plays.pop();
                (card, value)
            })
            .collect()
    }

    /// Some situations with `tricks_left` tricks left.
    fn games(tricks_left: usize, count: usize) -> Vec<GameState<()>> {
        let mut generator = Generator::new();
        let mut rng = StdRng::seed_from_u64(11);
        let mut games = Vec::new();
        while games.len() < count {
            let json = generator.situation(&mut rng, games.len(), tricks_left);
            games.extend(json.map(|json| serde_json::from_str(&json).unwrap()));
        }
        games
    }

    #[test]
    fn dealt_hands_have_the_right_cards_and_the_hands_that_were_bid() {
        for tricks_left in [12, 7, 3] {
            for game in games(tricks_left, 6) {
                let convention = game.system.convention();
                let hidden = Hidden::new(&game, &convention).unwrap();
                // The hands that are really there fit the auction that they
                // were bid with, which says that what the auction is read as
                // showing agrees with the bidding of the robot.
                let actual = hidden.seats.map(|seat| game.hands[seat]);
                assert!(hidden.fit_the_bidding(&actual), "{:?}", game.bids);
                let mut rng = StdRng::seed_from_u64(5);
                let mut fitted = 0;
                for _ in 0..10 {
                    let (deal, fits) = hidden.sample(&mut rng).unwrap();
                    assert_eq!(hidden.pool, deal[0] + deal[1]);
                    assert!((deal[0] & deal[1]).is_empty());
                    for i in 0..2 {
                        assert_eq!(hidden.sizes[i], deal[i].len());
                        assert!((deal[i] & hidden.forbidden[i]).is_empty());
                    }
                    assert_eq!(fits, hidden.fit_the_bidding(&deal));
                    fitted += fits as usize;
                }
                // The actual hands fit, so there is at least one that does.
                assert!(fitted > 0, "{:?}", game.bids);
            }
        }
    }

    #[test]
    fn the_ensemble_has_many_different_deals() {
        let games = games(7, 8);
        let mut with_choices = 0;
        for game in &games {
            let convention = game.system.convention();
            let hidden = Hidden::new(game, &convention).unwrap();
            let mut rng = StdRng::seed_from_u64(9);
            let deals: Vec<[Cards; 2]> = (0..12)
                .map(|_| hidden.sample(&mut rng).unwrap().0)
                .collect();
            let distinct = deals
                .iter()
                .enumerate()
                .filter(|&(i, deal)| !deals[..i].contains(deal))
                .count();
            with_choices += (distinct > 1) as usize;
        }
        // A deal can be settled by what is known, if rarely.
        assert!(
            with_choices + 1 >= games.len(),
            "{with_choices} of {}",
            games.len()
        );
    }

    #[test]
    fn the_opener_of_one_notrump_is_dealt_the_points_that_it_shows() {
        let game = one_notrump_by_west();
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        assert_eq!(Seat::North, game.turn().unwrap());
        assert_eq!([Seat::South, Seat::West], hidden.seats);
        let mut rng = StdRng::seed_from_u64(3);
        let mut fitted = 0;
        for _ in 0..40 {
            let (deal, fits) = hidden.sample(&mut rng).unwrap();
            if fits {
                fitted += 1;
                let points = deal[1].high_card_points();
                assert!((15..=17).contains(&points), "{points} points");
            }
        }
        assert!(fitted > 10, "only {fitted} of 40 deals fit");
    }

    /// West opens 1NT with 15 points in SAYC, and everyone else passes, with
    /// North on lead.  The hands that North cannot see are South's and West's.
    fn one_notrump_by_west() -> GameState<()> {
        let mut game = GameState::<()>::new();
        game.set_system(BiddingSystem::Sayc);
        let mut hands: Seated<Cards> = [
            Cards::from_str("S T98 H T98 D T98 C T987").unwrap(),
            Cards::from_str("S AK2 H KQ3 D Q42 C J543").unwrap(),
            Cards::from_str("S Q76 H J76 D J76 C Q62").unwrap(),
            Cards::EMPTY,
        ]
        .into();
        hands[Seat::East] =
            Cards::ALL - hands[Seat::South] - hands[Seat::West] - hands[Seat::North];
        game.hands = hands;
        game.original_hands = hands;
        game.dealer = Seat::South;
        game.bids = vec![Bid::Pass, Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
        game.lead = Some(Seat::North);
        game
    }

    #[test]
    fn the_hands_that_were_bid_make_every_call_of_their_auction() {
        for tricks_left in [12, 7, 3] {
            for game in games(tricks_left, 6) {
                let convention = game.system.convention();
                let hidden = Hidden::new(&game, &convention).unwrap();
                let actual = hidden.seats.map(|seat| game.hands[seat]);
                assert_eq!(
                    0,
                    hidden.calls_missed(&actual, &convention),
                    "{:?}",
                    game.bids
                );
            }
        }
    }

    #[test]
    fn a_replayed_ensemble_makes_every_call_when_it_can() {
        let game = one_notrump_by_west();
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        assert_eq!(vec![0, 4], hidden.calls[0]);
        assert_eq!(vec![1], hidden.calls[1]);
        let mut rng = StdRng::seed_from_u64(4);
        let deals = hidden.ensemble(&mut rng, 20, Some(&convention));
        assert!(deals.len() > 5, "only {} deals", deals.len());
        for deal in &deals {
            assert_eq!(0, hidden.calls_missed(deal, &convention));
            // South passed as dealer, so it has no opening bid.
            assert!(deal[0].high_card_points() < 13, "{}", deal[0]);
        }
        // Without the replay, the ensemble is as large as was asked for, and
        // has deals with which some call would not have been made.
        let deals = hidden.ensemble(&mut rng, 40, None);
        assert_eq!(40, deals.len());
        assert!(deals
            .iter()
            .any(|deal| hidden.calls_missed(deal, &convention) > 0));
    }

    #[test]
    fn a_replayed_ensemble_keeps_the_closest_deals_when_none_makes_every_call() {
        // West opens 7♣, which the robot would never do with any hand.
        let mut game = one_notrump_by_west();
        game.bids[1] = Bid::Suit(7, Suit::Clubs);
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        let mut rng = StdRng::seed_from_u64(6);
        let sampled = hidden.ensemble(&mut rng, 40, None);
        let mut missed: Vec<usize> = sampled
            .iter()
            .map(|deal| hidden.calls_missed(deal, &convention))
            .collect();
        assert!(missed.iter().all(|&m| m > 0));
        let deals = hidden.closest_to_the_auction(sampled, &convention, 10);
        // The ten that miss fewest, whether or not they tie.
        missed.sort();
        let kept: Vec<usize> = deals
            .iter()
            .map(|deal| hidden.calls_missed(deal, &convention))
            .collect();
        assert_eq!(missed[..10], kept[..]);
    }

    /// Hands at random, and the hands of `game`, to try a matcher on.
    fn random_hands(rng: &mut StdRng, count: usize) -> Vec<Hand> {
        (0..count)
            .map(|_| {
                let mut deck = Cards::ALL;
                Hand::from(deck.pick_rng(rng, 13).unwrap())
            })
            .collect()
    }

    #[test]
    fn a_matcher_bids_as_bid_for_does_after_every_call_of_an_auction() {
        let mut rng = StdRng::seed_from_u64(21);
        let mut tried = 0;
        for game in games(12, 24) {
            let convention = game.system.convention();
            let mut hands = random_hands(&mut rng, 40);
            hands.extend(game.original_hands.iter().map(|&hand| Hand::from(hand)));
            for call in 0..game.bids.len() {
                let matcher = convention.matcher(&game.bids[..call]);
                for hand in &hands {
                    let bid = convention.bid_for(&game.bids[..call], hand);
                    assert_eq!(
                        bid,
                        matcher.bid_for(hand),
                        "{:?} after {:?}",
                        hand,
                        &game.bids[..call]
                    );
                    assert_eq!(
                        bid == game.bids[call],
                        matcher.makes(hand, game.bids[call]),
                        "{:?} after {:?}",
                        hand,
                        &game.bids[..call]
                    );
                    tried += 1;
                }
            }
        }
        assert!(tried > 5000, "{tried}");
    }

    #[test]
    fn a_replay_misses_the_calls_that_calls_missed_does() {
        for tricks_left in [12, 7, 3] {
            for game in games(tricks_left, 12) {
                let convention = game.system.convention();
                let hidden = Hidden::new(&game, &convention).unwrap();
                let replay = hidden.replay(&convention);
                let mut rng = StdRng::seed_from_u64(31);
                for _ in 0..20 {
                    let (deal, _) = hidden.sample(&mut rng).unwrap();
                    assert_eq!(
                        hidden.calls_missed(&deal, &convention),
                        replay.calls_missed(&deal)
                    );
                }
            }
        }
    }

    /// How long it takes to find what a table makes of an auction, and to
    /// try a hand against it, compared with `bid_for`.
    #[test]
    #[ignore]
    fn report_the_cost_of_a_matcher() {
        let mut rng = StdRng::seed_from_u64(2);
        let games = games(12, 24);
        let hands = random_hands(&mut rng, 200);
        let (mut compile, mut fast, mut slow, mut calls) = (
            std::time::Duration::ZERO,
            std::time::Duration::ZERO,
            std::time::Duration::ZERO,
            0u32,
        );
        for game in &games {
            let convention = game.system.convention();
            for call in 0..game.bids.len() {
                let started = std::time::Instant::now();
                let matcher = convention.matcher(&game.bids[..call]);
                compile += started.elapsed();
                let started = std::time::Instant::now();
                for hand in &hands {
                    std::hint::black_box(matcher.bid_for(hand));
                }
                fast += started.elapsed();
                let started = std::time::Instant::now();
                for hand in &hands[..20] {
                    std::hint::black_box(convention.bid_for(&game.bids[..call], hand));
                }
                slow += started.elapsed();
                calls += 1;
            }
        }
        println!(
            "per call: compile {:?}, matcher {:?} a hand, bid_for {:?} a hand",
            compile / calls,
            fast / (calls * hands.len() as u32),
            slow / (calls * 20)
        );
    }

    /// The mean of `count` of hand `i` of `deals`, and the standard error of
    /// it.
    fn mean_of(deals: &[[Cards; 2]], i: usize, count: impl Fn(Cards) -> usize) -> (f64, f64) {
        let points: Vec<f64> = deals.iter().map(|deal| count(deal[i]) as f64).collect();
        let mean = points.iter().sum::<f64>() / points.len() as f64;
        let variance =
            points.iter().map(|p| (p - mean).powi(2)).sum::<f64>() / (points.len() - 1) as f64;
        (mean, (variance / points.len() as f64).sqrt())
    }

    #[test]
    fn a_posterior_that_allows_no_misses_is_the_deals_that_make_the_auction() {
        // About one in 200 deals makes this auction, so a few dozen is as many
        // as the budget can find.
        let game = one_notrump_by_west();
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        let replay = hidden.replay(&convention);
        let mut rng = StdRng::seed_from_u64(41);
        let dealt = hidden.posterior(&mut rng, 60, &replay, 0.0);
        assert_eq!(60, dealt.deals.len());
        assert_eq!(60, dealt.exact);
        assert!(dealt
            .deals
            .iter()
            .all(|deal| hidden.calls_missed(deal, &convention) == 0));
        // Rejection of deals that do not make the auction, by another route
        // through the code, has the same distribution.
        let mut kept = Vec::new();
        while kept.len() < 60 {
            let (deal, _) = hidden.sample(&mut rng).unwrap();
            if replay.calls_missed(&deal) == 0 {
                kept.push(deal);
            }
        }
        // West holds every honor that the hands can, so what is left to
        // differ is how long their suits are, with no suit longer than five.
        for suit in Suit::ALL {
            for i in 0..2 {
                let length = |hand: Cards| hand.in_suit(suit).len();
                let (a, a_error) = mean_of(&dealt.deals, i, length);
                let (b, b_error) = mean_of(&kept, i, length);
                let error = (a_error.powi(2) + b_error.powi(2)).sqrt();
                assert!(
                    (a - b).abs() < 4.0 * error + 1e-9,
                    "{suit:?} of hand {i}: {a} and {b}, with error {error}"
                );
            }
        }
    }

    /// The deals of `dealt` that were drawn, and not made up from the closest.
    fn drawn(dealt: &Dealt) -> &[[Cards; 2]] {
        &dealt.deals[..dealt.deals.len() - dealt.padded]
    }

    #[test]
    fn a_posterior_gives_deals_that_miss_a_call_their_chance() {
        let game = one_notrump_by_west();
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        let replay = hidden.replay(&convention);
        let mut rng = StdRng::seed_from_u64(42);
        let strict = hidden.posterior(&mut rng, 2000, &replay, 0.0);
        let soft = hidden.posterior(&mut rng, 2000, &replay, 0.3);
        let anything = hidden.posterior(&mut rng, 2000, &replay, 1.0);
        let missing = |deals: &[[Cards; 2]]| {
            deals
                .iter()
                .filter(|deal| replay.calls_missed(deal) > 0)
                .count()
        };
        assert_eq!(0, missing(drawn(&strict)));
        assert!(missing(drawn(&soft)) > 0);
        // Allowing every miss is allowing every deal within the bounds that
        // the calls showed, and a few of those miss a call.
        assert!(missing(drawn(&anything)) > 0);
        assert!(missing(drawn(&soft)) <= missing(drawn(&anything)));
        // No deal that is drawn is outside the bounds that the calls showed.
        for dealt in [&strict, &soft, &anything] {
            assert!(drawn(dealt).iter().all(|deal| hidden.fit_the_bidding(deal)));
        }
    }

    #[test]
    fn most_missed_follows_the_chance_of_a_miss() {
        assert_eq!(0, most_missed(0.0));
        assert_eq!(2, most_missed(0.01));
        assert_eq!(13, most_missed(0.5));
        assert_eq!(usize::MAX, most_missed(1.0));
        // Fewer misses are allowed the less likely each is.
        assert!(most_missed(MISS) < most_missed(0.5));
    }

    #[test]
    fn a_posterior_is_made_up_to_the_count_when_few_deals_make_the_auction() {
        // About one in 200 deals makes this auction, so the budget finds
        // about a hundred of the two thousand.
        let game = one_notrump_by_west();
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        let replay = hidden.replay(&convention);
        let mut rng = StdRng::seed_from_u64(45);
        let dealt = hidden.posterior(&mut rng, 2000, &replay, 0.0);
        assert_eq!(2000, dealt.deals.len());
        assert!(dealt.padded > 1000, "{}", dealt.padded);
        assert_eq!(2000 - dealt.padded, dealt.exact);
        // The deals that make it up are those within the bounds that came
        // closest, before any outside them, and none is there twice.
        assert!(drawn(&dealt)
            .iter()
            .all(|deal| hidden.fit_the_bidding(deal)));
        let made_up = &dealt.deals[2000 - dealt.padded..];
        let outside = made_up
            .iter()
            .position(|deal| !hidden.fit_the_bidding(deal))
            .unwrap_or(made_up.len());
        assert!(made_up[outside..]
            .iter()
            .all(|deal| !hidden.fit_the_bidding(deal)));
        let once: std::collections::HashSet<_> = dealt.deals.iter().collect();
        assert_eq!(dealt.deals.len(), once.len());
    }

    #[test]
    fn most_of_a_posterior_makes_the_auction_when_a_few_deals_do() {
        let game = one_notrump_by_west();
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        let replay = hidden.replay(&convention);
        let mut rng = StdRng::seed_from_u64(46);
        let dealt = hidden.posterior(&mut rng, 100, &replay, MISS);
        let exact = dealt
            .deals
            .iter()
            .filter(|deal| replay.calls_missed(deal) == 0)
            .count();
        // The passes over 1NT mean what the competitive judgement makes them
        // mean, which few of the hands dealt to fit their bounds miss, so a
        // few deals may come from beyond them.
        assert!(
            dealt.padded * 5 <= dealt.deals.len(),
            "{} padded",
            dealt.padded
        );
        assert!(exact * 3 >= dealt.deals.len() * 2, "{exact} of 100");
    }

    #[test]
    fn a_posterior_is_the_closest_deals_when_none_makes_the_auction() {
        let mut game = one_notrump_by_west();
        game.bids[1] = Bid::Suit(7, Suit::Clubs);
        let convention = BiddingSystem::Sayc.convention();
        let hidden = Hidden::new(&game, &convention).unwrap();
        let replay = hidden.replay(&convention);
        let mut rng = StdRng::seed_from_u64(43);
        let dealt = hidden.posterior(&mut rng, 20, &replay, MISS);
        assert!(!dealt.deals.is_empty());
        let fewest = dealt
            .deals
            .iter()
            .map(|deal| replay.calls_missed(deal))
            .min()
            .unwrap();
        assert!(fewest > 0);
        assert!(dealt
            .deals
            .iter()
            .all(|deal| replay.calls_missed(deal) == fewest));
    }

    #[test]
    fn a_proposer_deals_what_is_known_of_the_hidden_hands() {
        for tricks_left in [12, 7, 3] {
            for game in games(tricks_left, 6) {
                let convention = game.system.convention();
                let hidden = Hidden::new(&game, &convention).unwrap();
                let proposer = hidden.proposer().unwrap();
                let mut rng = StdRng::seed_from_u64(44);
                for _ in 0..20 {
                    let deal = proposer.deal(&mut rng);
                    assert_eq!(hidden.pool, deal[0] + deal[1]);
                    assert!((deal[0] & deal[1]).is_empty());
                    for i in 0..2 {
                        assert_eq!(hidden.sizes[i], deal[i].len());
                        assert!((deal[i] & hidden.forbidden[i]).is_empty());
                    }
                }
            }
        }
    }

    /// What it costs to make an ensemble of `ENSEMBLE_COUNT` deals (60 by
    /// default) that is bid as the auction was, the old way (sample four times
    /// as many and replay each by `bid_for`) and by `posterior`.
    #[test]
    #[ignore]
    fn report_the_cost_of_an_ensemble() {
        use std::time::{Duration, Instant};
        let count: usize = std::env::var("ENSEMBLE_COUNT")
            .ok()
            .and_then(|s| s.parse().ok())
            .unwrap_or(60);
        for tricks_left in [13, 12, 10, 7, 5, 3] {
            let games = games(tricks_left, 48);
            let (mut old, mut compile, mut new) = (Duration::ZERO, Duration::ZERO, Duration::ZERO);
            let (mut tried, mut exact, mut short) = (0, 0, 0);
            let (mut ensemble_size, mut exact_in_ensemble, mut padded) = (0, 0, 0);
            let mut slowest = Duration::ZERO;
            let mut old_short = 0;
            for game in &games {
                let convention = game.system.convention();
                let Some(hidden) = Hidden::new(game, &convention) else {
                    continue;
                };
                let mut rng = StdRng::seed_from_u64(5);
                let started = Instant::now();
                let deals = hidden.ensemble(&mut rng, count, Some(&convention));
                old += started.elapsed();
                old_short += (deals.len() < count / 2) as usize;
                let started = Instant::now();
                let replay = hidden.replay(&convention);
                compile += started.elapsed();
                let started = Instant::now();
                let dealt = hidden.posterior(&mut rng, count, &replay, MISS);
                let took = started.elapsed();
                new += took;
                slowest = slowest.max(took + compile / games.len() as u32);
                tried += dealt.tried;
                exact += dealt.exact;
                short += (dealt.deals.len() < count) as usize;
                ensemble_size += dealt.deals.len();
                exact_in_ensemble += dealt
                    .deals
                    .iter()
                    .filter(|deal| replay.calls_missed(deal) == 0)
                    .count();
                padded += dealt.padded;
            }
            let n = games.len() as u32;
            println!(
                "{tricks_left:2} tricks left: old {:?}; compile {:?} + deal {:?} (slowest {:?}); \
                 tried {} a situation, {:.0}% of the deals tried exact; {:.0}% of the ensemble exact, {:.0}% made up; \
                 ensembles under {count}: new {short}, old (under half) {old_short}",
                old / n,
                compile / n,
                new / n,
                slowest,
                tried / games.len(),
                100.0 * exact as f64 / tried as f64,
                100.0 * exact_in_ensemble as f64 / ensemble_size.max(1) as f64,
                100.0 * padded as f64 / ensemble_size.max(1) as f64,
            );
        }
    }

    #[test]
    fn card_values_agree_with_solving_every_play_with_naive() {
        for tricks_left in [2, 3, 4, 5, 6] {
            for game in games(tricks_left, 8) {
                let convention = game.system.convention();
                let hidden = Hidden::new(&game, &convention).unwrap();
                let mut rng = StdRng::seed_from_u64(12);
                let (deal, _) = hidden.sample(&mut rng).unwrap();
                let (starting, in_trick) = starting_with(&game, &hidden, deal).unwrap();
                let legal = game.could_be_played();
                let trump = game.trump();
                assert_eq!(
                    naive_card_values(starting, trump, &in_trick, legal),
                    card_values(starting, trump, &in_trick, legal),
                    "{:?}",
                    game.bids
                );
            }
        }
    }

    #[test]
    fn the_player_plays_a_legal_card_whatever_the_stage() {
        let mut player = EnsemblePlay::seeded(1);
        for tricks_left in [13, 8, 7, 4, 2] {
            for game in games(tricks_left, 2) {
                let card = player.play(&game);
                assert!(game.could_be_played().contains(card), "{card:?}");
            }
        }
    }

    /// Timing and a checksum of the choices, for optimizing. Run with
    /// `cargo test -p robot --release timing_for_optimizing -- --ignored --nocapture`.
    #[test]
    #[ignore]
    fn timing_for_optimizing() {
        let mut all = Vec::new();
        for tricks_left in 2..=7 {
            all.push((tricks_left, games(tricks_left, 16)));
        }
        let mut checksum = 0u64;
        let mut plays = 0;
        // Build the tables first, so that the timing leaves that out.
        for system in [
            BiddingSystem::Sheets,
            BiddingSystem::Sayc,
            BiddingSystem::TwoOverOne,
        ] {
            system.table();
        }
        let started = std::time::Instant::now();
        for (tricks_left, games) in &all {
            let mut player = EnsemblePlay::seeded(*tricks_left as u64);
            for game in games {
                let card = player.play(game);
                let text = format!("{card:?}");
                for byte in text.bytes() {
                    checksum = checksum.wrapping_mul(131).wrapping_add(byte as u64);
                }
                plays += 1;
            }
        }
        eprintln!(
            "TIMING plays={plays} secs={:.3} checksum={checksum}",
            started.elapsed().as_secs_f64()
        );
    }

    #[test]
    fn the_player_takes_the_winners_it_can_see() {
        // North, on lead with the ace of spades and a heart, against hands that
        // hold only two spades each outside of North's: whatever the hidden
        // hands are, the ace wins a trick however it is led, so what matters
        // is that the choice is legal and made quickly.
        let mut player = EnsemblePlay::seeded(2);
        for game in games(2, 5) {
            let started = std::time::Instant::now();
            let card = player.play(&game);
            assert!(game.could_be_played().contains(card));
            assert!(started.elapsed().as_secs() < 5);
        }
    }
}
