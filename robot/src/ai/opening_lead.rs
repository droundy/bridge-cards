//! The opening lead, which is made before the dummy is seen.
//!
//! The opening leader sees only their own hand and the auction, so the three
//! other hands are all hidden.  `Unseen` deals them again and again, as
//! `ensemble::Hidden` does for the two hands that are hidden later
//! in the play, keeping the deals that fit what the auction showed and coming
//! closest to being bid as the auction was.
//!
//! Solving every lead on each of those deals takes seconds a deal, so
//! [`likely_opening_leads`] guesses the order of the leads from the hand and
//! the auction alone.  It scores each card by a few things about it and its
//! suit (its length and honours, who bid it, whether it is trumps), with
//! weights fitted to double-dummy results on deals that fit the auctions that
//! the robot bids, by the ignored test `fit_opening_lead_weights`.

#[cfg(any(test, feature = "benchmarks"))]
use super::ensemble::{closest, Replay, ATTEMPTS, OVERSAMPLE};
#[cfg(any(test, feature = "benchmarks"))]
use super::Convention;
use crate::{Bid, GameState};
use bridge_deck::{Card, Cards, Suit};
#[cfg(any(test, feature = "benchmarks"))]
use bridge_deck::HandValuation;
#[cfg(any(test, feature = "benchmarks"))]
use rand::Rng;

#[cfg(any(test, feature = "benchmarks"))]
/// The three hands that the opening leader cannot see.
pub(crate) struct Unseen {
    /// The cards that the three hands hold between them.
    pool: Cards,
    /// What the bids of each hand show of it, as a minimum and a maximum.
    bounds: [(HandValuation, HandValuation); 3],
    /// The auction.
    bids: Vec<Bid>,
    /// Where in the auction each hand made its calls.
    calls: [Vec<usize>; 3],
}

#[cfg(any(test, feature = "benchmarks"))]
impl Unseen {
    /// What the opening leader knows of the other hands, or `None` when it is
    /// not the opening lead.
    pub(crate) fn new<C>(game: &GameState<C>, convention: &Convention) -> Option<Unseen> {
        let leader = game.turn()?;
        if !game.played.is_empty() || game.lead != Some(leader) {
            return None;
        }
        // The dummy, partner and the declarer, in the order of play.
        let seats = [leader + 1, leader + 2, leader + 3];
        Some(Unseen {
            pool: Cards::ALL - game.hands[leader],
            bounds: seats.map(|seat| convention.shown_by(game, seat)),
            bids: game.bids.clone(),
            calls: seats.map(|seat| game.calls_of(seat)),
        })
    }

    /// One deal of the three hands, at random.
    fn deal(&self, rng: &mut impl Rng) -> [Cards; 3] {
        let mut rest = self.pool;
        let first = rest.pick_rng(rng, 13).unwrap();
        let second = rest.pick_rng(rng, 13).unwrap();
        [first, second, rest]
    }

    /// Whether `deal` fits what the auction showed of each hand.
    fn fits(&self, deal: &[Cards; 3]) -> bool {
        (0..3).all(|i| {
            let (min, max) = self.bounds[i];
            deal[i].values().within(min, max)
        })
    }

    /// A deal that fits the auction, or after many tries one that does not.
    fn sample(&self, rng: &mut impl Rng) -> [Cards; 3] {
        let mut deal = self.deal(rng);
        for _ in 1..ATTEMPTS {
            if self.fits(&deal) {
                break;
            }
            deal = self.deal(rng);
        }
        deal
    }

    /// An ensemble of `count` deals that fit the auction, each of them the
    /// four hands in the order of play from the leader, whose hand is `hand`.
    /// With `replay`, a convention, it is the `count` of [`OVERSAMPLE`] times
    /// as many that come closest to being bid as the auction was by that
    /// convention (see [`closest`]).
    pub(crate) fn ensemble(
        &self,
        rng: &mut impl Rng,
        hand: Cards,
        count: usize,
        replay: Option<&Convention>,
    ) -> Vec<[Cards; 4]> {
        let sampled = if replay.is_some() {
            count * OVERSAMPLE
        } else {
            count
        };
        let mut deals: Vec<[Cards; 3]> = (0..sampled).map(|_| self.sample(rng)).collect();
        if let Some(convention) = replay {
            // Nobody has played a card yet.
            let replay = Replay::new(convention, &self.bids, &self.calls, [Cards::EMPTY; 3]);
            deals = closest(deals, count, |deal| replay.calls_missed(deal));
        }
        deals
            .into_iter()
            .map(|[dummy, partner, declarer]| [hand, dummy, partner, declarer])
            .collect()
    }
}

/// What the opening leader knows from the auction that a lead depends on.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Auction {
    trump: Option<Suit>,
    level: usize,
    /// Which suits each player bid, counting from the leader: 0 is the
    /// leader, 1 the dummy, 2 partner and 3 the declarer.
    bid: [[bool; 4]; 4],
    /// Who doubled or redoubled the contract last, counting from the leader.
    doubled_by: Option<usize>,
}

impl Auction {
    /// The auction of `game`, as the player whose turn it is sees it.
    pub(crate) fn new<C>(game: &GameState<C>) -> Option<Auction> {
        let leader = game.turn()?;
        Some(Auction::from_bids(game.bids.iter().enumerate().map(
            |(i, &bid)| {
                let seat = game.dealer + i;
                (seat - leader, bid)
            },
        )))
    }

    /// The auction of `bids`, each with its bidder counting from the leader.
    fn from_bids(bids: impl Iterator<Item = (usize, Bid)>) -> Auction {
        let mut auction = Auction {
            trump: None,
            level: 0,
            bid: [[false; 4]; 4],
            doubled_by: None,
        };
        for (seat, bid) in bids {
            match bid {
                Bid::Suit(level, suit) => {
                    auction.bid[seat][suit as usize] = true;
                    auction.trump = Some(suit);
                    auction.level = level;
                    auction.doubled_by = None;
                }
                Bid::NT(level) => {
                    auction.trump = None;
                    auction.level = level;
                    auction.doubled_by = None;
                }
                Bid::Double | Bid::Redouble => auction.doubled_by = Some(seat),
                Bid::Pass => {}
            }
        }
        auction
    }
}

/// The things about a lead that [`likely_opening_leads`] weighs.
const FEATURES: [&str; 35] = [
    "length of the suit / 4",
    "singleton",
    "doubleton",
    "points in the suit / 4",
    "ace without the king",
    "king without the ace or queen",
    "ace and king",
    "king and queen",
    "queen and jack",
    "jack and ten",
    "trumps",
    "partner bid the suit",
    "the dummy bid the suit",
    "the declarer bid the suit",
    "the leader bid the suit",
    "nobody bid the suit",
    "the top card of the suit",
    "the lowest card of the suit",
    "fourth from the top",
    "the top of two touching cards",
    "an honour",
    "an ace",
    "the top of a doubleton",
    "the top of three or more without an honour",
    "a singleton, holding trumps",
    "an ace against a slam",
    "the contract is doubled",
    "partner doubled, leading a suit an opponent bid",
    "doubled, leading trumps",
    "the lower of two touching cards",
    "the middle of three touching cards",
    "trumps, with dummy having bid a side suit",
    "a long suit against a high contract",
    "a long suit an opponent bid",
    "an ace in a suit an opponent bid",
];

/// The things about leading `card` from `hand` after `auction`, as
/// [`FEATURES`] names them.
fn features(auction: &Auction, hand: Cards, card: Card) -> [f64; FEATURES.len()] {
    let suit = card.suit();
    let holding = hand.in_suit(suit);
    let length = holding.len();
    let has = |rank: u8| holding.contains(Card::new(suit, rank));
    let (ace, king, queen, jack, ten) = (has(14), has(13), has(12), has(11), has(10));
    let higher = (holding & Cards::higher_than(card)).len();
    let trumps = |t: Suit| hand.in_suit(t).len();
    let is_trump = auction.trump == Some(suit);
    let bid = |seat: usize| auction.bid[seat][suit as usize];
    let honours = ace || king || queen || jack;
    let opponent_bid = bid(1) || bid(3);
    let f = |b: bool| b as u8 as f64;
    [
        length as f64 / 4.0,
        f(length == 1),
        f(length == 2),
        holding.high_card_points() as f64 / 4.0,
        f(ace && !king),
        f(king && !ace && !queen),
        f(ace && king),
        f(king && queen),
        f(queen && jack),
        f(jack && ten),
        f(is_trump),
        f(bid(2)),
        f(bid(1)),
        f(bid(3)),
        f(bid(0)),
        f(!(0..4).any(bid)),
        f(higher == 0),
        f(higher + 1 == length),
        f(higher == 3),
        f(card.rank() > 2 && holding.contains(Card::new(suit, card.rank() - 1))),
        f(card.rank() >= 10),
        f(card.rank() == 14),
        f(length == 2 && higher == 0),
        f(length >= 3 && higher == 0 && !honours),
        f(length == 1 && !is_trump && auction.trump.is_some_and(|t| trumps(t) > 0)),
        f(card.rank() == 14 && auction.level >= 6),
        f(auction.doubled_by.is_some()),
        f(auction.doubled_by == Some(2) && opponent_bid),
        f(auction.doubled_by.is_some() && is_trump),
        f(card.rank() < 14 && has(card.rank() + 1)),
        f(card.rank() > 2 && card.rank() < 14 && has(card.rank() + 1) && has(card.rank() - 1)),
        f(is_trump && (0..4).any(|s| s != suit as usize && auction.bid[1][s])),
        f(length >= 4 && auction.level >= 5),
        f(length >= 4 && opponent_bid),
        f(card.rank() == 14 && opponent_bid),
    ]
}

/// The weights of [`FEATURES`] against a notrump contract.
const NOTRUMP_WEIGHTS: [f64; FEATURES.len()] = [
    2.693, 0.005, -0.082, 0.807, -1.341, -0.972, 1.384, 1.145, -0.444, -0.186, 0.000, 1.197,
    -1.150, -1.500, 0.110, 1.437, -1.925, -0.958, -0.526, -0.319, 1.188, 0.201, -0.121, -0.115,
    0.000, 0.002, 0.000, 0.000, 0.000, 4.110, -0.369, 0.000, -0.214, -1.098, 0.009,
];

/// The weights of [`FEATURES`] against a suit contract.
const SUIT_WEIGHTS: [f64; FEATURES.len()] = [
    -0.492, 2.708, 1.398, -0.608, -2.871, -3.044, 2.321, 1.879, 1.007, 1.226, -2.189, 2.375,
    -1.021, -2.851, 0.544, 0.271, 2.680, 1.399, -0.976, 3.927, -0.352, 4.138, 1.570, -0.510, 2.573,
    0.101, -0.000, 0.000, -0.010, 0.595, 0.475, -0.324, 0.147, -0.198, 0.358,
];

/// How likely a lead of `card` is to be best, the higher the better.
fn lead_score(auction: &Auction, hand: Cards, card: Card, weights: &[f64; FEATURES.len()]) -> f64 {
    features(auction, hand, card)
        .iter()
        .zip(weights)
        .map(|(feature, weight)| feature * weight)
        .sum()
}

/// The fitted weights for leads against the contract of `auction`.
fn weights_for(auction: &Auction) -> &'static [f64; FEATURES.len()] {
    if auction.trump.is_some() {
        &SUIT_WEIGHTS
    } else {
        &NOTRUMP_WEIGHTS
    }
}

/// The cards of `hand`, the leads that are likeliest best after `auction`
/// first, as far as can be told from the hand and the auction alone.
pub(crate) fn likely_opening_leads(auction: &Auction, hand: Cards) -> Vec<Card> {
    let weights = weights_for(auction);
    let mut leads: Vec<(f64, Card)> = hand
        .map(|card| (lead_score(auction, hand, card, weights), card))
        .collect();
    leads.sort_by(|a, b| b.0.total_cmp(&a.0));
    leads.into_iter().map(|(_, card)| card).collect()
}

/// Opening leads to try [`likely_opening_leads`] on, for the fits in the tests
/// and for the "opening lead" benchmark.
#[cfg(any(test, feature = "benchmarks"))]
pub(crate) mod candidates {
    use super::*;
    use crate::situations::Generator;
    use rand::rngs::StdRng;
    use rand::SeedableRng;

    /// Opening leads that the robot bid to, `count` of them, the same every
    /// time for the same `seed`.
    pub(crate) fn opening_leads(seed: u64, count: usize) -> Vec<GameState<()>> {
        let mut generator = Generator::new();
        let mut rng = StdRng::seed_from_u64(seed);
        let mut games = Vec::new();
        let mut index = 10;
        while games.len() < count {
            // The tenth of each sixteen situations is the defender on lead.
            if let Some(json) = generator.situation(&mut rng, index, 13) {
                let game: GameState<()> = serde_json::from_str(&json).unwrap();
                if game.played.is_empty() {
                    games.push(game);
                }
            }
            index += 16;
        }
        games
    }
}

#[cfg(test)]
mod tests {
    use super::candidates::*;
    use super::*;
    use crate::ai::fitting;
    use bridge_deck::{Card, Suit};
    use bridge_solver::DoubleDummy;
    use rand::rngs::StdRng;
    use rand::SeedableRng;

    /// The deals that fit an opening lead are put in order by the calls that
    /// they miss, by a replay of the auction, and a replay misses the calls
    /// that asking the convention about every call does.
    #[test]
    fn a_replay_of_the_auction_misses_the_calls_that_the_robot_would_not_make() {
        let mut rng = StdRng::seed_from_u64(3);
        for game in opening_leads(2, 6) {
            let convention = game.system.convention();
            let unseen = Unseen::new(&game, &convention).unwrap();
            let replay = Replay::new(&convention, &unseen.bids, &unseen.calls, [Cards::EMPTY; 3]);
            for _ in 0..10 {
                let deal = unseen.sample(&mut rng);
                let missed: usize = (0..3)
                    .map(|i| {
                        let hand = deal[i].values();
                        unseen.calls[i]
                            .iter()
                            .filter(|&&call| convention.bid_for(&unseen.bids[..call], &hand) != unseen.bids[call])
                            .count()
                    })
                    .sum();
                assert_eq!(replay.calls_missed(&deal), missed);
            }
        }
    }

    #[test]
    fn the_ensemble_leads_one_of_the_likeliest_leads() {
        use crate::ai::ensemble::EnsemblePlay;
        use crate::ai::PlayAI;
        for game in opening_leads(3, 1) {
            let hand = game.hands[game.turn().unwrap()];
            let likeliest = likely_opening_leads(&Auction::new(&game).unwrap(), hand);
            let lead = EnsemblePlay::seeded(4).replaying_the_auction().play(&game);
            assert!(likeliest[..2].contains(&lead), "{lead} of {likeliest:?}");
        }
    }

    #[test]
    fn the_unseen_hands_are_the_other_three() {
        for game in opening_leads(1, 6) {
            let convention = game.system.convention();
            let unseen = Unseen::new(&game, &convention).unwrap();
            let leader = game.turn().unwrap();
            let mut rng = StdRng::seed_from_u64(2);
            for deal in unseen.ensemble(&mut rng, game.hands[leader], 4, Some(&convention)) {
                assert_eq!(game.hands[leader], deal[0]);
                assert_eq!(Cards::ALL, deal[0] + deal[1] + deal[2] + deal[3]);
                assert!(deal.iter().all(|hand| hand.len() == 13));
            }
        }
    }

    /// How long each way of valuing the opening leads takes on a deal, on
    /// `OPENING_LEAD_SITUATIONS` (12) opening leads with two deals each: the
    /// exact tricks of every lead or of the four likeliest, or the tricks of
    /// the deal and then only whether each lead takes them.
    #[test]
    #[ignore]
    fn report_the_cost_of_asking_less() {
        let count = std::env::var("OPENING_LEAD_SITUATIONS")
            .ok()
            .and_then(|n| n.parse().ok())
            .unwrap_or(12);
        let mut times = [0.0; 4];
        let mut deals = 0;
        for game in opening_leads(5, count) {
            let convention = game.system.convention();
            let unseen = Unseen::new(&game, &convention).unwrap();
            let hand = game.hands[game.turn().unwrap()];
            let likely = likely_opening_leads(&Auction::new(&game).unwrap(), hand);
            let trump = game.trump();
            let mut rng = StdRng::seed_from_u64(6);
            for deal in unseen.ensemble(&mut rng, hand, 2, Some(&convention)) {
                let mut time = |i: usize, f: &mut dyn FnMut()| {
                    let started = std::time::Instant::now();
                    f();
                    times[i] += started.elapsed().as_secs_f64();
                };
                time(0, &mut || {
                    DoubleDummy::new(trump).tricks_after_each(deal, &[]);
                });
                time(1, &mut || {
                    let mut solver = DoubleDummy::new(trump);
                    for &lead in &likely[..4] {
                        solver.tricks_after(deal, &[lead]);
                    }
                });
                for (i, leads) in [(2, &likely[..]), (3, &likely[..4])] {
                    time(i, &mut || {
                        let mut solver = DoubleDummy::new(trump);
                        let best = solver.tricks(deal);
                        for &lead in leads {
                            solver.takes_at_least_after(deal, &[lead], best);
                        }
                    });
                }
                deals += 1;
            }
        }
        let names = [
            "exact, every lead",
            "exact, four leads",
            "yes or no, every lead",
            "yes or no, four leads",
        ];
        for (name, time) in names.iter().zip(times) {
            println!("{name}: {:.3} s a deal", time / deals as f64);
        }
    }

    fn bid_name(bid: Bid) -> String {
        let suit = |suit: Suit| ['C', 'D', 'H', 'S'][suit as usize];
        match bid {
            Bid::Pass => "P".into(),
            Bid::Double => "X".into(),
            Bid::Redouble => "XX".into(),
            Bid::Suit(level, s) => format!("{level}{}", suit(s)),
            Bid::NT(level) => format!("{level}N"),
        }
    }

    fn card_pair(card: Card) -> (usize, u8) {
        (card.suit() as usize, card.rank())
    }

    /// Writes, for opening leads that the robot bid to, the double-dummy
    /// tricks that the defenders take with each lead, on deals of the hidden
    /// hands that fit the auction, one JSON object per line, to the file
    /// `OPENING_LEAD_DATA`.  `OPENING_LEAD_SITUATIONS` (400), `OPENING_LEAD_DEALS`
    /// (6) and `OPENING_LEAD_SEED` (1) say how many and which.  The auction
    /// gives each call's seat counting from the leader: 1 is the dummy, 2
    /// partner and 3 the declarer.  Suits are 0 for clubs to 3 for spades.
    #[test]
    #[ignore]
    fn collect_opening_lead_data() {
        let var = |name: &str, default: u64| {
            std::env::var(name)
                .ok()
                .and_then(|v| v.parse().ok())
                .unwrap_or(default)
        };
        let path = std::env::var("OPENING_LEAD_DATA").expect("OPENING_LEAD_DATA");
        let count = var("OPENING_LEAD_SITUATIONS", 400) as usize;
        let deals = var("OPENING_LEAD_DEALS", 6) as usize;
        let seed = var("OPENING_LEAD_SEED", 1);
        let games = opening_leads(seed, count);
        let threads = std::thread::available_parallelism().map_or(4, |n| n.get());
        let next = std::sync::atomic::AtomicUsize::new(0);
        let lines = std::sync::Mutex::new(Vec::new());
        std::thread::scope(|scope| {
            for _ in 0..threads {
                scope.spawn(|| {
                    loop {
                        let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        let Some(game) = games.get(i) else {
                            break;
                        };
                        let convention = game.system.table();
                        let unseen = Unseen::new(game, convention).unwrap();
                        let leader = game.turn().unwrap();
                        let hand = game.hands[leader];
                        let mut rng = StdRng::seed_from_u64(i as u64);
                        let trump = game.trump();
                        let values: Vec<Vec<(usize, u8, usize)>> = unseen
                            .ensemble(&mut rng, hand, deals, Some(convention))
                            .into_iter()
                            .map(|deal| {
                                DoubleDummy::new(trump)
                                    .tricks_after_each(deal, &[])
                                    .into_iter()
                                    .map(|(card, tricks)| {
                                        let (suit, rank) = card_pair(card);
                                        (suit, rank, tricks)
                                    })
                                    .collect()
                            })
                            .collect();
                        let bids: Vec<(usize, String)> = game
                            .bids
                            .iter()
                            .enumerate()
                            .map(|(j, &bid)| {
                                let seat = game.dealer + j;
                                (seat - leader, bid_name(bid))
                            })
                            .collect();
                        let line = serde_json::json!({
                            "situation": i,
                            "system": format!("{:?}", game.system),
                            "bids": bids,
                            "hand": hand.map(card_pair).collect::<Vec<_>>(),
                            "trump": trump.map(|suit| suit as usize),
                            "deals": values,
                        });
                        lines.lock().unwrap().push((i, line.to_string()));
                    }
                });
            }
        });
        let mut lines = lines.into_inner().unwrap();
        lines.sort();
        let text: String = lines.into_iter().map(|(_, line)| line + "\n").collect();
        std::fs::write(path, text).unwrap();
    }

    /// An opening lead from the data that `collect_opening_lead_data` writes:
    /// the auction, the hand, and the mean double-dummy tricks of each lead.
    struct Lead {
        auction: Auction,
        hand: Cards,
        values: Vec<(Card, f64)>,
        /// The mean tricks of each lead over the first half of the deals,
        /// and over the rest.
        halves: [Vec<(Card, f64)>; 2],
        /// The tricks of each lead on each deal of the first half.
        first_deals: Vec<Vec<(Card, f64)>>,
    }

    fn parse_bid(name: &str) -> Bid {
        let suit = |c: u8| Suit::ALL[b"CDHS".iter().position(|&s| s == c).unwrap()];
        match name {
            "P" => Bid::Pass,
            "X" => Bid::Double,
            "XX" => Bid::Redouble,
            _ => {
                let level = (name.as_bytes()[0] - b'0') as usize;
                match name.as_bytes()[1] {
                    b'N' => Bid::NT(level),
                    c => Bid::Suit(level, suit(c)),
                }
            }
        }
    }

    /// The leads in the files `paths`, comma-separated.
    fn read_leads(paths: &str) -> Vec<Lead> {
        let card = |pair: &serde_json::Value| {
            Card::new(
                Suit::ALL[pair[0].as_u64().unwrap() as usize],
                pair[1].as_u64().unwrap() as u8,
            )
        };
        let text: Vec<String> = paths
            .split(',')
            .map(|path| std::fs::read_to_string(path.trim()).unwrap())
            .collect();
        text.iter()
            .flat_map(|text| text.lines())
            .map(|line| {
                let json: serde_json::Value = serde_json::from_str(line).unwrap();
                let bids = json["bids"].as_array().unwrap().iter().map(|bid| {
                    (
                        bid[0].as_u64().unwrap() as usize,
                        parse_bid(bid[1].as_str().unwrap()),
                    )
                });
                let hand = json["hand"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(card)
                    .fold(Cards::EMPTY, Cards::insert);
                let deals = json["deals"].as_array().unwrap();
                let means = |deals: &[serde_json::Value]| -> Vec<(Card, f64)> {
                    hand.map(|lead| {
                        let total: u64 = deals
                            .iter()
                            .map(|deal| {
                                let found =
                                    deal.as_array().unwrap().iter().find(|v| card(v) == lead);
                                found.unwrap()[2].as_u64().unwrap()
                            })
                            .sum();
                        (lead, total as f64 / deals.len() as f64)
                    })
                    .collect()
                };
                let half = deals.len().div_ceil(2);
                Lead {
                    auction: Auction::from_bids(bids),
                    hand,
                    values: means(deals),
                    halves: [means(&deals[..half]), means(&deals[half..])],
                    first_deals: deals[..half]
                        .iter()
                        .map(|deal| means(std::slice::from_ref(deal)))
                        .collect(),
                }
            })
            .filter(|lead: &Lead| lead.halves.iter().all(|half| !half[0].1.is_nan()))
            .collect()
    }

    type Weights = [f64; FEATURES.len()];

    /// The mean tricks of the lead that `choose` makes, over `leads`.
    fn mean_tricks(leads: &[&Lead], mut choose: impl FnMut(&Lead) -> Card) -> f64 {
        let total: f64 = leads
            .iter()
            .map(|lead| {
                let card = choose(lead);
                lead.values.iter().find(|&&(c, _)| c == card).unwrap().1
            })
            .sum();
        total / leads.len() as f64
    }

    fn greedy(lead: &Lead, weights: &Weights) -> Card {
        lead.hand
            .max_by(|&a, &b| {
                lead_score(&lead.auction, lead.hand, a, weights).total_cmp(&lead_score(
                    &lead.auction,
                    lead.hand,
                    b,
                    weights,
                ))
            })
            .unwrap()
    }

    /// Weights that make leads with the most tricks the likeliest, fitted to
    /// `leads` by gradient ascent on the mean tricks of a lead chosen at
    /// random with odds that grow exponentially with its score, less
    /// `penalty` times the size of the weights.
    fn fit(leads: &[&Lead], penalty: f64) -> Weights {
        let mut weights = [0.0; FEATURES.len()];
        let rate = 1.0;
        // `OPENING_LEAD_FEATURES` fits only the first that many features, to
        // see what the rest add.
        let active: usize = std::env::var("OPENING_LEAD_FEATURES")
            .ok()
            .and_then(|n| n.parse().ok())
            .unwrap_or(FEATURES.len());
        for _ in 0..2000 {
            let mut gradient = weights.map(|w| -penalty * w);
            gradient[active..].fill(0.0);
            for lead in leads {
                let features: Vec<Weights> = lead
                    .values
                    .iter()
                    .map(|&(card, _)| features(&lead.auction, lead.hand, card))
                    .collect();
                let scores: Vec<f64> = features
                    .iter()
                    .map(|f| f.iter().zip(&weights).map(|(f, w)| f * w).sum())
                    .collect();
                let odds = fitting::softmax(scores);
                let mean: f64 = odds.iter().zip(&lead.values).map(|(p, v)| p * v.1).sum();
                for ((p, (_, value)), f) in odds.iter().zip(&lead.values).zip(&features) {
                    for k in 0..FEATURES.len() {
                        gradient[k] += p * (value - mean) * f[k] / leads.len() as f64;
                    }
                }
            }
            for k in 0..active {
                weights[k] += rate * gradient[k];
            }
        }
        weights
    }

    fn by_contract(leads: &[Lead], notrump: bool) -> Vec<&Lead> {
        leads
            .iter()
            .filter(|lead| lead.auction.trump.is_none() == notrump)
            .collect()
    }

    /// Fits the weights of the lead features to the data in the file
    /// `OPENING_LEAD_DATA`, as `collect_opening_lead_data` writes it, picking
    /// the penalty on the size of the weights by five-fold cross-validation,
    /// and prints the weights.
    #[test]
    #[ignore]
    fn fit_opening_lead_weights() {
        let leads = read_leads(&std::env::var("OPENING_LEAD_DATA").expect("OPENING_LEAD_DATA"));
        for notrump in [true, false] {
            let leads = by_contract(&leads, notrump);
            let mut best = (f64::MIN, 0.0);
            for penalty in [0.0, 0.001, 0.003, 0.01, 0.03, 0.1] {
                let mut total = 0.0;
                for fold in 0..5 {
                    let train: Vec<&Lead> = leads
                        .iter()
                        .enumerate()
                        .filter(|(i, _)| i % 5 != fold)
                        .map(|(_, l)| *l)
                        .collect();
                    let test: Vec<&Lead> = leads
                        .iter()
                        .enumerate()
                        .filter(|(i, _)| i % 5 == fold)
                        .map(|(_, l)| *l)
                        .collect();
                    let weights = fit(&train, penalty);
                    total += mean_tricks(&test, |lead| greedy(lead, &weights)) * test.len() as f64;
                }
                let tricks = total / leads.len() as f64;
                println!("notrump {notrump}, penalty {penalty}: {tricks:.4} tricks held out");
                if tricks > best.0 {
                    best = (tricks, penalty);
                }
            }
            let weights = fit(&leads, best.1);
            println!("{} leads, penalty {}:", leads.len(), best.1);
            for (name, weight) in FEATURES.iter().zip(weights) {
                println!("    {weight:.3}, // {name}");
            }
        }
    }

    /// Compares the leads of `likely_opening_leads` with those of the robot's
    /// `opening_lead`, a lead at random, and the best lead on the deals of the
    /// data, on the data in the file `OPENING_LEAD_DATA`.  Also says how often
    /// the best lead is among the first few of `likely_opening_leads`, and how
    /// much is lost by solving only those.
    #[test]
    #[ignore]
    fn report_opening_leads() {
        let leads = read_leads(&std::env::var("OPENING_LEAD_DATA").expect("OPENING_LEAD_DATA"));
        let value =
            |values: &[(Card, f64)], card: Card| values.iter().find(|v| v.0 == card).unwrap().1;
        let best_by = |values: &[(Card, f64)], cards: &[Card]| {
            // Of leads as good, the first.
            cards
                .iter()
                .copied()
                .min_by(|&a, &b| value(values, b).total_cmp(&value(values, a)))
                .unwrap()
        };
        for notrump in [true, false] {
            let leads = by_contract(&leads, notrump);
            // Every lead is scored on the second half of the deals, which
            // nothing chooses by but `best`, which is the most there is.
            let score = |choose: &mut dyn FnMut(&Lead) -> f64| {
                leads.iter().map(|lead| choose(lead)).sum::<f64>() / leads.len() as f64
            };
            let all = |lead: &Lead| lead.hand.collect::<Vec<Card>>();
            println!(
                "{} {} leads, tricks on other deals: best {:.3}, likely {:.3}, robot {:.3}, random {:.3}",
                leads.len(),
                if notrump { "notrump" } else { "suit" },
                score(&mut |lead| value(&lead.halves[1], best_by(&lead.halves[1], &all(lead)))),
                score(&mut |lead| value(&lead.halves[1], likely_opening_leads(&lead.auction, lead.hand)[0])),
                // The robot's lead is partly at random, so take the mean of many.
                score(&mut |lead| {
                    (0..20)
                        .map(|_| value(&lead.halves[1], super::super::opening_lead(lead.auction.trump, lead.hand)))
                        .sum::<f64>()
                        / 20.0
                }),
                score(&mut |lead| all(lead).iter().map(|&c| value(&lead.halves[1], c)).sum::<f64>() / 13.0),
            );
            // An ensemble that solves only the first k leads, choosing by
            // the first half of the deals.
            for k in [1, 2, 3, 4, 6, 13] {
                let tricks = score(&mut |lead| {
                    let first = likely_opening_leads(&lead.auction, lead.hand);
                    value(&lead.halves[1], best_by(&lead.halves[0], &first[..k]))
                });
                println!("  ensemble of the first {k}: {tricks:.3}");
            }
            // An ensemble that asks less of the solver: on each deal, only
            // whether each lead loses nothing to the best lead there, or
            // also whether it loses no more than one trick.
            for cap in [1.0, 2.0] {
                for k in [4, 13] {
                    let tricks = score(&mut |lead| {
                        let first = likely_opening_leads(&lead.auction, lead.hand);
                        let first = &first[..k];
                        let loss = |card: Card| -> f64 {
                            lead.first_deals
                                .iter()
                                .map(|deal| {
                                    let best = deal.iter().map(|v| v.1).fold(f64::MIN, f64::max);
                                    (best - value(deal, card)).min(cap)
                                })
                                .sum()
                        };
                        let chosen = first
                            .iter()
                            .copied()
                            .min_by(|&a, &b| loss(a).total_cmp(&loss(b)))
                            .unwrap();
                        value(&lead.halves[1], chosen)
                    });
                    println!("  ensemble of the first {k}, losses capped at {cap}: {tricks:.3}");
                }
            }
        }
    }
}
