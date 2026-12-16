//! Choosing the slam count from the input: everything a bidder uses to decide.
//!
//! An *input* is what the seat knows when it decides: its own hand, exactly,
//! and what the bidding has told of partner's, which is a range of partner's
//! points in one of the units a bid is made in (high-card points, with length
//! points, or with short points; or nothing at all) and a least length in
//! partner's trump suit, if partner has bid it.  The *count* is a function of
//! the input alone, and its chance of making slam is the table of how often
//! the inputs with that count (and trump class) have made it.  Nothing here
//! needs partner's real hand, and the table needs no deals of partner's hand:
//! it is the frequency of success among every deal under every true input.
//!
//! Every deal counts under every input that is true of it (all the ranges of
//! [`LOWS`] and [`HIGHS`] that hold partner's real points, and every least
//! length that partner's real trumps allow), each deal with the same total
//! weight among the four ways of telling points (nothing, high-card points,
//! length points, short points), and a count's table is fitted from the
//! other three folds of the deals than the one being scored, so that the loss
//! is out of sample.  The measure is the entropy, in bits, of whether the
//! slam made, given the count and the trump class, over the contested
//! inputs: those where the points that partner is expected to have make a
//! slam a possibility.
//!
//! The partner's part of the count is the *mean* of what partner has given
//! what the seat holds and what it has been told ([`Priors`]), taken from the
//! deals' own statistics; the midpoint of a range, which assumes partner has
//! half the points the seat lacks, loses much more.
//!
//! The ignored tests need `PURE_DATA`, the deals solved from before the
//! opening lead, for instance
//! `PURE_DATA='target/slam-dd/dd-*.jsonl' cargo test -p robot --release select_slam_features -- --ignored --nocapture`.

use super::*;
use crate::ai::datagen::{records_in, SEATS, STRAINS};
use rayon::prelude::*;

/// What a seat knows of its own hand, as the count may use it.
const OWN: [&str; 15] = [
    "length points",
    "length points in trumps",
    "length points in side suits",
    "short points (halves)",
    "unprotected honours",
    "aces",
    "kings",
    "side suits with first-round control",
    "side suits with second-round control",
    "losers (new losing trick count, doubled)",
    "key cards",
    "trump honours (A K Q)",
    "points in trumps",
    "trump length",
    "points (beyond 1 each)",
];
const NO: usize = OWN.len();

/// What partner is expected to hold, beyond points, as a statistic of partner's
/// hand given the seat's and what has been told: aces, kings, losers and
/// length points.
const PARTNER: [&str; 18] = [
    "partner's points (beyond 1 each)",
    "partner's aces",
    "partner's kings",
    "partner's losers",
    "partner's length points",
    "partner's key cards (mean)",
    "partner's side controls (mean)",
    "partner's key cards, as told",
    "partner's side controls, as told",
    "key cards missing beyond one (told)",
    "side controls missing beyond one (told)",
    "partner's key cards when told (count)",
    "partner's points when key cards are told",
    "partner's side controls when told (count)",
    "partner's points when controls are told",
    "partner's short points when shown (halves)",
    "my honours opposite partner's shown shortness",
    "a splinter is shown",
];

/// The weights of the count, in order: each of [`OWN`], each of [`PARTNER`],
/// and partner's trumps beyond three.
const NF: usize = NO + PARTNER.len() + 2;
/// The weight on partner's trumps beyond three, and on the seat's short points when the two hands have an eight-card fit.
const BEYOND: usize = NF - 2;
const FIT_SHORT: usize = NF - 1;

/// The name of the weight `k`.
/// A way of splitting the questions, by question, telling and length.
type Split = Box<dyn Fn(&Question, &Told, &Length) -> usize + Sync>;

/// A test of what was told.
type TellingTest = Box<dyn Fn(&Told) -> bool + Sync>;

fn name(k: usize) -> &'static str {
    match k {
        k if k < NO => OWN[k],
        k if k < BEYOND => PARTNER[k - NO],
        BEYOND => "partner's trumps beyond three",
        _ => "short points with an eight-card fit",
    }
}

/// The lowest points that a told range starts at, and the highest it ends at.
const LOWS: [u8; 14] = [4, 6, 8, 10, 11, 12, 13, 14, 15, 16, 17, 18, 20, 22];
const HIGHS: [u8; 11] = [7, 9, 11, 12, 13, 14, 15, 16, 17, 19, 21];

/// The least lengths of partner's trump suit that a bid may tell.
const LENGTHS: [u8; 5] = [0, 3, 4, 5, 6];

/// The units of points that a bid is made in: high-card points, with length
/// points, with short points.
const UNITS: usize = 3;
const KEYS: usize = 41;
const STATS: usize = 7;
const VALUES: usize = 42;

fn units_of(hand: &HandValuation) -> [usize; UNITS] {
    [hand.hcp, hand.lhcp, hand.shcp2 / 2].map(|v| usize::from(v).min(40))
}

/// The side suits, those that are not `trumps`, in which the hand has
/// first-round control.
fn side_controls(hand: &HandValuation, trumps: Option<Suit>) -> u8 {
    Suit::ALL.into_iter().filter(|&suit| Some(suit) != trumps && hand.first_round_control[suit] > 0).count() as u8
}

/// A statistic of partner's hand: points, aces, kings, losers, length points,
/// key cards in `trumps`, and side suits with first-round control.
fn stat(partner: &HandValuation, s: usize, trumps: Option<Suit>) -> f64 {
    match s {
        0 => f64::from(partner.hcp),
        1 => f64::from(partner.aces),
        2 => f64::from(partner.kings),
        3 => f64::from(partner.nltc2),
        4 => f64::from(partner.lhcp - partner.hcp),
        5 => trumps.map_or(f64::from(partner.aces), |t| f64::from(partner.keycards[t])),
        _ => f64::from(side_controls(partner, trumps)),
    }
}

/// What the seat's hand is, as far as it says what partner has of statistic `s`.
fn key(mine: &HandValuation, s: usize, trumps: Option<Suit>) -> usize {
    usize::from(match s {
        1 => mine.aces,
        2 => mine.kings,
        5 => trumps.map_or(mine.aces, |t| mine.keycards[t]),
        6 => side_controls(mine, trumps),
        _ => mine.hcp,
    })
}

/// What partner has on average, given what the seat holds and what has been
/// told, from the statistics of all the deals.
struct Priors {
    /// The counts and sums of each statistic, for each key, unit and value of
    /// the unit, as a running total over the values.
    prefix: Vec<(f64, f64)>,
    /// Each statistic's mean for each key.
    prior: Vec<f64>,
    /// Partner's trumps, given the seat's length and the least told.
    length: Vec<f64>,
}

impl Priors {
    fn new(records: &[crate::ai::datagen::Record]) -> Priors {
        let mut cells = vec![(0.0f64, 0.0f64); 2 * STATS * KEYS * UNITS * VALUES];
        let mut prior = vec![(0.0f64, 0.0f64); 2 * STATS * KEYS];
        let mut lengths = vec![[0.0f64; 14]; 14];
        for record in records {
            for me in SEATS {
                let (mine, partner) = (record.hands[me].values(), record.hands[me + 2].values());
                let units = units_of(&partner);
                for s in 0..STATS {
                    // The statistics of a suit are taken for each of the four.
                    for trumps in if s >= 5 { vec![Some(Suit::Clubs), Some(Suit::Diamonds), Some(Suit::Hearts), Some(Suit::Spades), None] } else { vec![None] } {
                        let (k, x) = (key(&mine, s, trumps), stat(&partner, s, trumps));
                        let slot = if s >= 5 && trumps.is_none() { s + STATS } else { s };
                        prior[slot * KEYS + k].0 += 1.0;
                        prior[slot * KEYS + k].1 += x;
                        for (u, &v) in units.iter().enumerate() {
                            let cell = &mut cells[((slot * KEYS + k) * UNITS + u) * VALUES + v + 1];
                            cell.0 += 1.0;
                            cell.1 += x;
                        }
                    }
                }
                for suit in Suit::ALL {
                    lengths[usize::from(mine.length[suit])][usize::from(partner.length[suit])] += 1.0;
                }
            }
        }
        for run in cells.chunks_mut(VALUES) {
            for v in 1..VALUES {
                run[v] = (run[v].0 + run[v - 1].0, run[v].1 + run[v - 1].1);
            }
        }
        let length = (0..14 * 14)
            .map(|i| {
                let (n, c) = (i / 14, i % 14);
                let (count, sum) = (c..14).fold((0.0, 0.0), |(count, sum), l| (count + lengths[n][l], sum + lengths[n][l] * l as f64));
                if count > 0.0 { sum / count } else { c as f64 }
            })
            .collect();
        Priors { prefix: cells, prior: prior.into_iter().map(|(n, x)| if n > 0.0 { x / n } else { 0.0 }).collect(), length }
    }

    /// The mean of statistic `s` of partner's hand, when partner's points in
    /// `unit` are between `low` and `high`, given the seat's `mine`.
    fn mean(&self, s: usize, mine: &HandValuation, trumps: Option<Suit>, unit: usize, low: usize, high: usize) -> f64 {
        let k = key(mine, s, trumps);
        let slot = if s >= 5 && trumps.is_none() { s + STATS } else { s };
        let base = ((slot * KEYS + k) * UNITS + unit) * VALUES;
        let ((n1, x1), (n0, x0)) = (self.prefix[base + high + 1], self.prefix[base + low]);
        if n1 - n0 >= 30.0 {
            (x1 - x0) / (n1 - n0)
        } else if s == 0 {
            self.prior[k].max(low as f64)
        } else {
            self.prior[slot * KEYS + k]
        }
    }

    /// The mean number of partner's cards in a suit in which the seat holds
    /// `n`, when partner has at least `least` of them.
    fn trumps(&self, n: u8, least: u8) -> f64 {
        self.length[usize::from(n) * 14 + usize::from(least)]
    }
}

/// One way of telling partner's points that is true and contested.
struct Told {
    /// Its weight among the questions' ways.
    weight: f32,
    /// The mean of partner's points, and then of each of [`PARTNER`].
    mean: [f32; STATS],
    /// The way of telling points (0 nothing, then a unit), the kind of range
    /// (0 none, 1 open, 2 closed, 3 upper), and the key cards that partner and
    /// the seat hold together when partner has told its own, or 11.
    group: u8,
    kind: u8,
    /// The side suits that the seat and partner control together, when
    /// partner has told its own, or 11.
    control_total: u8,
    key_cards: u8,
    /// How far what partner has told of its key cards, and then of its side
    /// controls, is above the mean; 0 when not told.
    told: [f32; 11],
}

/// One way of telling partner's trumps.
struct Length {
    weight: f32,
    /// The least length told, as an index of [`LENGTHS`].
    least: u8,
    /// The trump class, 0 to 4 for 6 to 10 trumps together.
    class: u8,
    /// Partner's mean trumps beyond three.
    beyond: f32,
}

/// A deal, a seat and a trump suit: the seat's own features, the tricks that
/// its side takes there, and every input that is true of the deal.
struct Question {
    strain: Option<Suit>,
    /// The seat's losers (half-losing tricks, 0 to 28) and trump length.
    losers: u8,
    trumps: u8,
    points: f32,
    own: [f32; NO],
    taken: u8,
    fold: u8,
    /// One of 20 parts of the deals, for the errors of the IMPs.
    sub: u8,
    told: Vec<Told>,
    lengths: Vec<Length>,
}

/// The twentieths of the deals that the errors of the IMPs are taken from.
const SUBS: usize = 20;

/// What [`Data::imps_detail`] finds.
struct Imps {
    gain: f64,
    cutoffs: (f64, f64),
    bid: f64,
    total: f64,
    by_sub: Vec<f64>,
    /// The IMPs an input gains from a small slam bid at each twentieth of chance (no grand slam), and from a grand slam bid at each at the best small-slam cutoff.
    curve6: Vec<f64>,
    curve7: Vec<f64>,
}

impl Imps {
    /// The IMPs an input gains over `other`'s count (on the same inputs), and the error of that.
    fn over(&self, other: &Imps) -> String {
        let d: Vec<f64> = self.by_sub.iter().zip(&other.by_sub).map(|(a, b)| a - b).collect();
        let mean = d.iter().sum::<f64>() / d.len() as f64;
        let var = d.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / (d.len() as f64 - 1.0);
        format!("{:+.4} ± {:.4}", mean * d.len() as f64 / self.total, (var / d.len() as f64).sqrt() * d.len() as f64 / self.total)
    }
}

struct Data {
    questions: Vec<Question>,
    /// A slam is ruled out, and counted as the lowest count, when partner has
    /// told its key cards and the sides hold no more than `key_gate` of them
    /// (-1: never), or has told its side controls and the sides have no more
    /// than `control_gate`.
    key_gate: i16,
    control_gate: i16,
    /// The folds that [`Data::evaluate`] over everything counts, for tuning on some of the deals.
    tune_folds: [bool; 4],
    /// Whether the side is vulnerable when the contracts are scored.
    vulnerable: bool,
}

/// The cells of a table of chances: by fold, trump class and count.
const CELLS: usize = 4 * 6 * 70;

impl Data {
    fn new(records: &[crate::ai::datagen::Record], seats: usize, rule: PointsRule, notrump: bool) -> Data {
        let priors = Priors::new(records);
        let contest: f64 = std::env::var("CONTEST").map_or(26.0, |n| n.parse().unwrap());
        let questions = records
            .par_iter()
            .enumerate()
            .flat_map_iter(|(index, record)| {
                let chosen: Vec<_> = if seats == 4 { SEATS.to_vec() } else { vec![SEATS[record.seed as usize % 4]] };
                let mut out = Vec::new();
                for me in chosen {
                    let Some(taken) = record.solved(me) else { continue };
                    let (mine, partner) = (record.hands[me].values(), record.hands[me + 2].values());
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        if strain.is_some() == notrump {
                            continue;
                        }
                        let trumps = strain;
                        let amounts = amounts(&mine, &mine, &HandValuation::MAX, strain, true);
                        let n = trumps.map_or(0, |t| mine.length[t]);
                        let length_points = f32::from(mine.lhcp - mine.hcp);
                        let in_trumps = f32::from(n.saturating_sub(4));
                        let side = || Suit::ALL.into_iter().filter(move |&suit| Some(suit) != trumps);
                        let own = [
                            length_points,
                            in_trumps,
                            length_points - in_trumps,
                            f32::from(amounts[Part::Short as usize]),
                            f32::from(amounts[Part::Unprotected as usize]),
                            f32::from(mine.aces),
                            f32::from(mine.kings),
                            side().filter(|&suit| mine.first_round_control[suit] > 0).count() as f32,
                            side().filter(|&suit| mine.second_round_control[suit] > 0).count() as f32,
                            f32::from(mine.nltc2),
                            f32::from(trumps.map_or(mine.aces, |t| mine.keycards[t])),
                            f32::from(trumps.map_or(0, |t| mine.ace_in_suit[t] + mine.king_in_suit[t] + mine.queen_in_suit[t])),
                            f32::from(trumps.map_or(0, |t| mine.hcp_in_suit[t])),
                            f32::from(n),
                            f32::from(mine.hcp),
                        ];
                        // Every way of telling partner's points that is true:
                        // nothing; and in each unit a range that starts at one
                        // of LOWS, ends at one of HIGHS, or both.
                        let real = units_of(&partner);
                        let mut told = Vec::new();
                        let mut counts = [0usize; 1 + UNITS];
                        let mut ranges: Vec<(usize, usize, usize)> = vec![(0, 0, 40)];
                        counts[0] = 1;
                        for (u, &v) in real.iter().enumerate().take(UNITS) {
                            let lows = LOWS.iter().map(|&l| usize::from(l)).filter(|&l| l <= v);
                            let highs: Vec<usize> = HIGHS.iter().map(|&h| usize::from(h)).filter(|&h| h >= v).collect();
                            for l in lows {
                                ranges.push((1 + u, l, 40));
                                ranges.extend(highs.iter().filter(|&&h| h >= l + 2 && h <= l + 9).map(|&h| (1 + u, l, h)));
                            }
                            ranges.extend(highs.iter().filter(|&&h| h <= 11).map(|&h| (1 + u, 0, h)));
                        }
                        for &(g, ..) in &ranges {
                            counts[g] += 1;
                        }
                        counts[0] = 1;
                        let own_key = trumps.map_or(mine.aces, |t| mine.keycards[t]);
                        let partner_key = trumps.map_or(partner.aces, |t| partner.keycards[t]);
                        // What partner may also have told: its key cards (a
                        // reply to Blackwood), and the side suits it controls
                        // (cue bids), or neither or both.
                        let told_share: f32 = std::env::var("TOLD").map_or(0.45, |n| n.parse().unwrap());
                        let also: [(bool, bool, f32); 4] = [(false, false, 1.0 - told_share), (true, false, told_share / 3.0), (false, true, told_share / 3.0), (true, true, told_share / 3.0)];
                        for (g, low, high) in ranges {
                            let u = g.saturating_sub(1);
                            let mut mean: [f32; STATS] = std::array::from_fn(|s| priors.mean(s, &mine, trumps, u, low, high) as f32);
                            // Only the contested inputs are kept: where the points partner is expected to have make slam possible.
                            if f64::from(mine.hcp) + f64::from(mean[0]) < contest {
                                continue;
                            }
                            mean[0] = rule.estimate(f64::from(mine.hcp), u, low, high, f64::from(mean[0])) as f32;
                            // A splinter: partner shows a singleton or void in a side suit, with four trumps or more.
                            let short = trumps.and_then(|t| Suit::ALL.into_iter().filter(|&suit| suit != t && partner.length[suit] <= 1 && partner.hcp_in_suit[suit] <= 1).min_by_key(|&suit| partner.length[suit]));
                            let splinter_share: f32 = if short.is_some() { std::env::var("SPLINTER").map_or(0.3, |n| n.parse().unwrap()) } else { 0.0 };
                            for ((keycards, controls, chance), splinter) in also.iter().flat_map(|&a| [(a, false), (a, true)]).filter(|&(_, splinter)| !splinter || short.is_some()) {
                                let chance = chance * if splinter { splinter_share } else { 1.0 - splinter_share };
                                let (shortness, wasted) = match (splinter, short) {
                                    (true, Some(suit)) => {
                                        let length = usize::from(partner.length[suit]);
                                        let honours = if length == 0 { mine.ace_in_suit[suit] + mine.king_in_suit[suit] + mine.queen_in_suit[suit] } else { mine.king_in_suit[suit] + mine.queen_in_suit[suit] };
                                        (f32::from(short_halves(4, length)), f32::from(honours))
                                    }
                                    _ => (0.0, 0.0),
                                };
                                let exact = [stat(&partner, 5, trumps) as f32 - mean[5], stat(&partner, 6, trumps) as f32 - mean[6]];
                                let kind = if g == 0 { 0 } else if high == 40 { 1 } else if low == 0 { 3 } else { 2 };
                                told.push(Told {
                                    group: g as u8,
                                    kind,
                                    control_total: if controls { side_controls(&mine, trumps) + side_controls(&partner, trumps) } else { 11 },
                                    key_cards: if keycards { own_key + partner_key } else { 11 },
                                    weight: chance / (4.0 * counts[g] as f32),
                                    mean,
                                    told: [
                                        if keycards { exact[0] } else { 0.0 },
                                        if controls { exact[1] } else { 0.0 },
                                        if keycards { f32::from(4u8.saturating_sub(own_key + partner_key)) } else { 0.0 },
                                        if controls { f32::from(2u8.saturating_sub(side_controls(&mine, trumps) + side_controls(&partner, trumps))) } else { 0.0 },
                                        if keycards { f32::from(partner_key) } else { 0.0 },
                                        if keycards { mean[0] } else { 0.0 },
                                        if controls { f32::from(side_controls(&partner, trumps)) } else { 0.0 },
                                        if controls { mean[0] } else { 0.0 },
                                        shortness,
                                        wasted,
                                        if splinter { 1.0 } else { 0.0 },
                                    ],
                                });
                            }
                        }
                        let lengths: Vec<Length> = if let Some(trumps) = trumps {
                            let ok: Vec<u8> = LENGTHS.iter().copied().filter(|&c| c <= partner.length[trumps]).collect();
                            ok.iter()
                                .enumerate()
                                .map(|(i, &c)| {
                                    let l = priors.trumps(n, c);
                                    Length { weight: 1.0 / ok.len() as f32, least: i as u8, class: ((f64::from(n) + l).round().clamp(6.0, 10.0) as u8) - 6, beyond: (l - 3.0).max(0.0) as f32 }
                                })
                                .collect()
                        } else {
                            vec![Length { weight: 1.0, least: 0, class: 5, beyond: 0.0 }]
                        };
                        if told.is_empty() {
                            continue;
                        }
                        out.push(Question { strain: trumps, losers: mine.nltc2, trumps: n, points: f32::from(mine.hcp), own, taken: taken[s], fold: (index % 4) as u8, sub: (index % 20) as u8, told, lengths });
                    }
                }
                out
            })
            .collect();
        Data { questions, key_gate: -1, control_gate: -1, tune_folds: [true; 4], vulnerable: false }
    }

    /// The count of an input.
    fn counts(&self, q: &Question, w: &[f64; NF], tricks: u8, mut each: impl FnMut(f32, &Told, &Length, usize)) {
        let base = f64::from(q.points) + (0..NO).map(|k| w[k] * f64::from(q.own[k])).sum::<f64>();
        for told in &q.told {
            let add = f64::from(told.mean[0])
                + (0..STATS).map(|k| w[NO + k] * f64::from(told.mean[k])).sum::<f64>()
                + (0..11).map(|k| w[NO + STATS + k] * f64::from(told.told[k])).sum::<f64>();
            for length in &q.lengths {
                // A splinter shows four trumps or more.
                if told.told[10] > 0.5 && length.least < 2 {
                    continue;
                }
                let count = base + add + w[BEYOND] * f64::from(length.beyond) + if length.class >= 2 && length.class < 5 { w[FIT_SHORT] * f64::from(q.own[3]) } else { 0.0 };
                // A grand slam needs one more key card.
                // At notrump the key cards are the four aces, and there are four suits to control.
                let nt = i16::from(q.strain.is_none());
                let key_gate = if self.key_gate >= 0 { self.key_gate + i16::from(tricks == 13) - nt } else { -1 };
                let control_gate = if self.control_gate >= 0 { self.control_gate + nt } else { -1 };
                let ruled_out = i16::from(told.key_cards) <= key_gate || i16::from(told.control_total) <= control_gate;
                each(told.weight * length.weight, told, length, if ruled_out { 0 } else { count.round().clamp(1.0, 69.0) as usize });
            }
        }
    }

    /// The chance of making `tricks` for each cell of a table: by the other
    /// three folds' deals than the cell's own fold.
    fn chances(&self, w: &[f64; NF], tricks: u8) -> Vec<f64> {
        let zero = || vec![[0.0f64; 2]; CELLS];
        let table = self
            .questions
            .par_iter()
            .fold(zero, |mut acc, q| {
                let made = f64::from(u8::from(q.taken >= tricks));
                self.counts(q, w, tricks, |weight, _, length, bin| {
                    let cell = &mut acc[usize::from(q.fold) * 420 + usize::from(length.class) * 70 + bin];
                    cell[0] += f64::from(weight);
                    cell[1] += f64::from(weight) * made;
                });
                acc
            })
            .reduce(zero, |mut a, b| {
                for (x, y) in a.iter_mut().zip(&b) {
                    x[0] += y[0];
                    x[1] += y[1];
                }
                a
            });
        (0..CELLS)
            .map(|i| {
                let (f, rest) = (i / 420, i % 420);
                let (n, m) = (0..4).filter(|&g| g != f).fold((0.0, 0.0), |(n, m), g| (n + table[g * 420 + rest][0], m + table[g * 420 + rest][1]));
                ((m + 0.0005) / (n + 0.001)).clamp(0.001, 0.999)
            })
            .collect()
    }

    /// The mean entropy of whether `tricks` were taken, in bits, over the
    /// inputs, by tables from the other folds; and over just `fold`.
    fn evaluate(&self, w: &[f64; NF], tricks: u8, fold: Option<usize>) -> f64 {
        let chances = self.chances(w, tricks);
        let (loss, weight) = self
            .questions
            .par_iter()
            .filter(|q| fold.map_or(self.tune_folds[usize::from(q.fold)], |f| usize::from(q.fold) == f))
            .map(|q| {
                let made = q.taken >= tricks;
                let (mut loss, mut total) = (0.0f64, 0.0f64);
                self.counts(q, w, tricks, |weight, _, length, bin| {
                    let p = chances[usize::from(q.fold) * 420 + usize::from(length.class) * 70 + bin];
                    loss -= f64::from(weight) * if made { p.ln() } else { (1.0 - p).ln() };
                    total += f64::from(weight);
                });
                (loss, total)
            })
            .reduce(|| (0.0, 0.0), |a, b| (a.0 + b.0, a.1 + b.1));
        loss / weight / std::f64::consts::LN_2
    }

    /// The IMPs gained from bidding slam by the chances of the count `w`,
    /// over stopping in game, at the best cutoffs for bidding a small slam
    /// and a grand slam (the chances at or above which to bid them), over the
    /// inputs that `keep` allows; for each twentieth of the deals.
    fn imps_detail(&self, w: &[f64; NF], keep: &(dyn Fn(&Told) -> bool + Sync)) -> Imps {
        use crate::ai::knowledge::imps;
        let vulnerable = self.vulnerable;
        let score = move |level: usize, strain: Option<Suit>, _doubled: bool, tricks: usize| score_by(vulnerable, level, strain, tricks);
        let (c12, c13) = (self.chances(w, 12), self.chances(w, 13));
        const B: usize = 20;
        let bucket = |p: f64| ((p * B as f64) as usize).min(B - 1);
        // By part of the deals and the buckets of the chances of 12 and of 13 tricks: the weight and the IMPs that a small and a grand slam gain over game.
        let cells = self
            .questions
            .par_iter()
            .fold(
                || vec![[0.0f64; 3]; SUBS * B * B],
                |mut acc, q| {
                    let game = match q.strain { None => 3, Some(Suit::Hearts | Suit::Spades) => 4, _ => 5 };
                    let taken = usize::from(q.taken);
                    let base = score(game, q.strain, false, taken);
                    let (g6, g7) = (f64::from(imps(score(6, q.strain, false, taken) - base)), f64::from(imps(score(7, q.strain, false, taken) - base)));
                    // The count may be ruled out differently for a grand
                    // slam, so each slam's chance is read at its own count.
                    let mut small = Vec::new();
                    self.counts(q, w, 12, |weight, _, length, bin| small.push((weight, length.class, bin)));
                    let mut at = 0;
                    self.counts(q, w, 13, |_, told, _, bin13| {
                        let (weight, class, bin12) = small[at];
                        at += 1;
                        if !keep(told) {
                            return;
                        }
                        let base_cell = usize::from(q.fold) * 420 + usize::from(class) * 70;
                        let cell = &mut acc[usize::from(q.sub) * B * B + bucket(c12[base_cell + bin12]) * B + bucket(c13[base_cell + bin13])];
                        let weight = f64::from(weight);
                        cell[0] += weight;
                        cell[1] += weight * g6;
                        cell[2] += weight * g7;
                    });
                    acc
                },
            )
            .reduce(
                || vec![[0.0f64; 3]; SUBS * B * B],
                |mut a, b| {
                    for (x, y) in a.iter_mut().zip(&b) {
                        for k in 0..3 {
                            x[k] += y[k];
                        }
                    }
                    a
                },
            );
        // What the cutoffs gain in each part of the deals.
        let gain_at = |t6: usize, t7: usize, sub: Option<usize>| -> (f64, f64, f64) {
            let (mut gain, mut bid, mut total) = (0.0, 0.0, 0.0);
            for (i, cell) in cells.iter().enumerate() {
                if sub.is_some_and(|s| i / (B * B) != s) {
                    continue;
                }
                let (i12, i13) = ((i / B) % B, i % B);
                total += cell[0];
                if i13 >= t7 && t7 < B {
                    gain += cell[2];
                    bid += cell[0];
                } else if i12 >= t6 && t6 < B {
                    gain += cell[1];
                    bid += cell[0];
                }
            }
            (gain, bid, total)
        };
        let mut best = (f64::MIN, 0, 0);
        for t6 in 0..=B {
            for t7 in 0..=B {
                let gain = gain_at(t6, t7, None).0;
                if gain > best.0 {
                    best = (gain, t6, t7);
                }
            }
        }
        let (gain, bid, total) = gain_at(best.1, best.2, None);
        let curve6 = (0..=B).map(|t| gain_at(t, B, None).0 / total).collect();
        let curve7 = (0..=B).map(|t| gain_at(best.1, t, None).0 / total).collect();
        Imps {
            curve6,
            curve7,
            gain: gain / total,
            cutoffs: (best.1 as f64 / B as f64, best.2 as f64 / B as f64),
            bid: bid / total,
            total,
            by_sub: (0..SUBS).map(|sub| { let (g, _, _) = gain_at(best.1, best.2, Some(sub)); g }).collect(),
        }
    }

    /// [`Data::imps_detail`] over every input: the IMPs an input gains, the cutoffs, and how often a slam is bid.
    fn imps_of(&self, w: &[f64; NF]) -> (f64, (f64, f64), f64) {
        let i = self.imps_detail(w, &|_| true);
        (i.gain, i.cutoffs, i.bid)
    }

    /// The weights of `free` moved a step at a time from `w` while they
    /// lower the loss.
    fn tune(&self, w: [f64; NF], free: &[usize], tricks: u8) -> ([f64; NF], f64) {
        self.tune_to(w, free, tricks, &[1.0, 0.5, 0.25, 0.125])
    }

    /// [`Data::tune`] by the steps given.
    fn tune_to(&self, mut w: [f64; NF], free: &[usize], tricks: u8, steps: &[f64]) -> ([f64; NF], f64) {
        let mut best = self.evaluate(&w, tricks, None);
        for &step in steps {
            loop {
                let mut improved = false;
                for &k in free {
                    for d in [-step, step] {
                        let mut trial = w;
                        trial[k] += d;
                        let e = self.evaluate(&trial, tricks, None);
                        if e < best - 1e-7 {
                            (best, w, improved) = (e, trial, true);
                        }
                    }
                }
                if !improved {
                    break;
                }
            }
        }
        (w, best)
    }
}

fn data() -> Data {
    let mut data = unrestricted();
    data.key_gate = std::env::var("KEY_GATE").map_or(-1, |n| n.parse().unwrap());
    data.control_gate = std::env::var("CONTROL_GATE").map_or(-1, |n| n.parse().unwrap());
    data.vulnerable = std::env::var("VUL").is_ok();
    data
}

/// How the seat estimates partner's high-card points from a told range.
#[derive(Clone, Copy, Debug, PartialEq)]
enum PointsRule {
    /// The mean of what partner has given the seat's points: a lookup.
    Mean,
    /// The middle of a closed range, the least and a bit more of an open
    /// one, and a third of the points the seat lacks (below the top of an
    /// upper range) when nothing is told; the told units as if they were
    /// high-card points.
    Plain,
    /// [`PointsRule::Plain`], with length points taken off a range of them.
    Adjusted,
    /// The middle of a closed range, and the least of an open one and a
    /// quarter of the way from there to 21 (hcp), the same with a point off
    /// a range of length points or of short points or not.
    Quarter,
    QuarterPlain,
}

impl PointsRule {
    fn estimate(self, mine: f64, unit: usize, low: usize, high: usize, mean: f64) -> f64 {
        if self == PointsRule::Mean {
            return mean;
        }
        let third = (40.0 - mine) / 3.0;
        if matches!(self, PointsRule::Quarter | PointsRule::QuarterPlain) {
            let shift = if self == PointsRule::Quarter && unit > 0 { 1.0 } else { 0.0 };
            let (a, b) = (low as f64 - shift, high as f64 - shift);
            let tune = |name: &str, default: f64| std::env::var(name).map_or(default, |n| n.parse().unwrap());
            return if low == 0 && high == 40 {
                third + tune("NONE_ADD", 0.0)
            } else if high == 40 {
                a + (21.0 - a) / tune("OPEN_K", 4.0)
            } else if low == 0 {
                tune("UPPER_F", 0.72) * b
            } else {
                (a + b) / 2.0 + tune("CLOSED_ADD", 0.0)
            };
        }
        let (low, high) = (low as f64, high as f64);
        let shift = if self == PointsRule::Adjusted && unit == 1 { 1.0 } else { 0.0 };
        let estimate = if low == 0.0 && high == 40.0 {
            third
        } else if high == 40.0 {
            (low + 1.5).max(third.min(low + 3.0))
        } else if low == 0.0 {
            third.min(high - 1.0)
        } else {
            (low + high) / 2.0
        };
        estimate - if high == 40.0 && low == 0.0 { 0.0 } else { shift }
    }
}

fn unrestricted() -> Data {
    let mut records = records_in(&std::env::var("PURE_DATA").expect("PURE_DATA names the deals, as in target/slam-dd/dd-*.jsonl"));
    if let Ok(n) = std::env::var("DEALS") {
        records.truncate(n.parse().unwrap());
    }
    let seats = std::env::var("SEATS_PER_DEAL").map_or(1, |n| n.parse().unwrap());
    let rule = match std::env::var("PTS_RULE").as_deref() {
        Ok("plain") => PointsRule::Plain,
        Ok("adjusted") => PointsRule::Adjusted,
        Ok("quarter") => PointsRule::Quarter,
        Ok("quarter-plain") => PointsRule::QuarterPlain,
        _ => PointsRule::Mean,
    };
    Data::new(&records, seats, rule, std::env::var("NOTRUMP").is_ok())
}

fn describe(w: &[f64; NF], set: &[usize]) -> String {
    set.iter().map(|&k| format!("{} {:+.2}", name(k), w[k])).collect::<Vec<_>>().join(", ")
}

/// Adds the features that lower the entropy most, one at a time, each time
/// fitting all weights again.
#[test]
#[ignore = "needs PURE_DATA"]
fn select_slam_features() {
    let tricks: u8 = std::env::var("TRICKS").map_or(12, |n| n.parse().unwrap());
    let data = data();
    println!("ROW {} questions, {} inputs a question", data.questions.len(), data.questions.iter().map(|q| q.told.len() * q.lengths.len()).sum::<usize>() / data.questions.len());
    let mut w = [0.0; NF];
    let nothing = data.evaluate(&w, tricks, None);
    println!("ROW points alone, with partner's mean points: {nothing:.4} bits an input");
    let mut set: Vec<usize> = Vec::new();
    let mut loss = nothing;
    for round in 0..9 {
        let mut best: Option<(usize, [f64; NF], f64)> = None;
        for k in (0..NF).filter(|k| !set.contains(k)) {
            let (trial, e) = data.tune(w, &[k], tricks);
            if best.as_ref().is_none_or(|b| e < b.2) {
                best = Some((k, trial, e));
            }
        }
        let (k, _, _) = best.unwrap();
        set.push(k);
        let (tuned, e) = data.tune(best.unwrap().1, &set, tricks);
        println!("ROW {round}: + {:<42} {e:.4} bits ({:+.2}% of the last)   {}", name(k), 100.0 * (e - loss) / loss, describe(&tuned, &set));
        (w, loss) = (tuned, e);
    }
}

/// The index of the weight called `wanted`.
fn index(wanted: &str) -> usize {
    (0..NF).find(|&k| name(k) == wanted).unwrap_or_else(|| panic!("no weight {wanted}"))
}

/// The weights of the count that today's formula effectively has, in the
/// terms of the input: short points, unprotected honours, partner's trumps.
fn old_parts() -> [f64; NF] {
    let mut w = [0.0; NF];
    (w[index("short points (halves)")], w[index("unprotected honours")], w[BEYOND]) = (0.5, -0.5, 0.62);
    w
}

/// What each count is worth in IMPs, and in bits for both slams.
#[test]
#[ignore = "needs PURE_DATA"]
fn weigh_slam_counts() {
    let data = data();
    let selected = {
        let mut w = [0.0; NF];
        for (n, x) in [("length points in side suits", -0.12), ("unprotected honours", -0.38), ("short points (halves)", 0.38), ("partner's trumps beyond three", 1.38), ("side suits with first-round control", 0.62), ("partner's losers", -0.25), ("side suits with second-round control", 0.5), ("length points in trumps", 0.5), ("trump honours (A K Q)", 0.12)] {
            w[index(n)] = x;
        }
        w
    };
    for (label, w) in [("points alone", [0.0; NF]), ("short, unprotected, partner's trumps", old_parts()), ("selected", selected)] {
        let (gain, (t6, t7), bid) = data.imps_of(&w);
        println!("ROW {label:<40} small slam {:.4} bits, grand {:.4} bits;  {gain:+.4} IMPs an input over game, bidding a small slam at {:.0}% and a grand at {:.0}%, slam in {:.1}% of inputs", data.evaluate(&w, 12, None), data.evaluate(&w, 13, None), 100.0 * t6, 100.0 * t7, 100.0 * bid);
    }
}

/// How much more the table of chances tells when it is also split by what
/// `split` says of an input (0 to 11), as a share of the entropy of the table
/// of the count alone, out of sample: what the count has left out.
fn residual(data: &Data, w: &[f64; NF], tricks: u8, split: &(dyn Fn(&Question, &Told, &Length) -> usize + Sync)) -> f64 {
    const V: usize = 256;
    let zero = || vec![[0.0f64; 2]; CELLS * V];
    let table = data
        .questions
        .par_iter()
        .fold(zero, |mut acc, q| {
            let made = f64::from(u8::from(q.taken >= tricks));
            data.counts(q, w, tricks, |weight, told, length, bin| {
                let cell = &mut acc[(usize::from(q.fold) * 420 + usize::from(length.class) * 70 + bin) * V + split(q, told, length).min(V - 1)];
                cell[0] += f64::from(weight);
                cell[1] += f64::from(weight) * made;
            });
            acc
        })
        .reduce(zero, |mut a, b| {
            for (x, y) in a.iter_mut().zip(&b) {
                x[0] += y[0];
                x[1] += y[1];
            }
            a
        });
    // The chance of a cell of the count alone, and of the cell split, from the other folds.
    let others = |f: usize, rest: usize, v: Option<usize>| -> f64 {
        let (n, m) = (0..4).filter(|&g| g != f).fold((0.0, 0.0), |(n, m), g| {
            let range = match v {
                Some(v) => v..v + 1,
                None => 0..V,
            };
            range.fold((n, m), |(n, m), v| (n + table[(g * 420 + rest) * V + v][0], m + table[(g * 420 + rest) * V + v][1]))
        });
        // A split cell falls back on the count's own chance when it has little data.
        ((m + 0.0005) / (n + 0.001)).clamp(0.001, 0.999)
    };
    let both = data
        .questions
        .par_iter()
        .map(|q| {
            let made = q.taken >= tricks;
            let (mut base, mut split_loss) = (0.0f64, 0.0f64);
            data.counts(q, w, tricks, |weight, told, length, bin| {
                let rest = usize::from(length.class) * 70 + bin;
                let f = usize::from(q.fold);
                let v = split(q, told, length).min(V - 1);
                let (pb, ps) = (others(f, rest, None), {
                    // Shrink the split cell toward the count's chance by 50 weight units.
                    let (n, m) = (0..4).filter(|&g| g != f).fold((0.0, 0.0), |(n, m), g| (n + table[(g * 420 + rest) * V + v][0], m + table[(g * 420 + rest) * V + v][1]));
                    ((m + 50.0 * pb_of(&table, f, rest)) / (n + 50.0)).clamp(0.001, 0.999)
                });
                let weight = f64::from(weight);
                base -= weight * if made { pb.ln() } else { (1.0 - pb).ln() };
                split_loss -= weight * if made { ps.ln() } else { (1.0 - ps).ln() };
            });
            (base, split_loss)
        })
        .reduce(|| (0.0, 0.0), |a, b| (a.0 + b.0, a.1 + b.1));
    100.0 * (both.0 - both.1) / both.0
}

/// The chance of a cell of the count alone, over every value of the split, from the folds other than `f`.
fn pb_of(table: &[[f64; 2]], f: usize, rest: usize) -> f64 {
    const V: usize = 256;
    let (n, m) = (0..4).filter(|&g| g != f).fold((0.0, 0.0), |(n, m), g| (0..V).fold((n, m), |(n, m), v| (n + table[(g * 420 + rest) * V + v][0], m + table[(g * 420 + rest) * V + v][1])));
    ((m + 0.0005) / (n + 0.001)).clamp(0.001, 0.999)
}

/// What each thing left out of the count would tell if the table were also split by it.
#[test]
#[ignore = "needs PURE_DATA"]
fn what_the_count_leaves_out() {
    let tricks: u8 = std::env::var("TRICKS").map_or(12, |n| n.parse().unwrap());
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let w = final_weights();
    println!("ROW the count's own entropy: {:.4} bits", data.evaluate(&w, tricks, None));
    let splits: Vec<(&str, Split)> = vec![
        ("the way of telling points", Box::new(|_, t, _| usize::from(t.group))),
        ("the kind of range", Box::new(|_, t, _| usize::from(t.kind))),
        ("least trumps told", Box::new(|_, _, l| usize::from(l.least))),
        ("key cards the sides hold, if told", Box::new(|_, t, _| usize::from(t.key_cards))),
        ("the seat's key cards", Box::new(|q, _, _| q.own[index("key cards")] as usize)),
        ("the seat's aces", Box::new(|q, _, _| q.own[index("aces")] as usize)),
        ("the seat's kings", Box::new(|q, _, _| q.own[index("kings")] as usize)),
        ("the seat's losers", Box::new(|q, _, _| usize::from(q.losers) / 2)),
        ("the seat's trump length", Box::new(|q, _, _| usize::from(q.trumps))),
        ("the seat's trump honours", Box::new(|q, _, _| q.own[index("trump honours (A K Q)")] as usize)),
        ("the seat's own points", Box::new(|q, _, _| (q.points as usize).saturating_sub(10))),
        ("the seat's side first-round controls", Box::new(|q, _, _| q.own[index("side suits with first-round control")] as usize)),
        ("the seat's side second-round controls", Box::new(|q, _, _| q.own[index("side suits with second-round control")] as usize)),
        ("the seat's short points", Box::new(|q, _, _| q.own[index("short points (halves)")] as usize)),
        (
            "key cards, kind of range, way of telling and my trump length together",
            Box::new(|q, t, _| {
                let keys = match t.key_cards { 11 => 0, 0..=3 => 1, 4 => 2, _ => 3 };
                ((keys * 4 + usize::from(t.kind)) * 4 + usize::from(t.group)) * 4 + usize::from(q.trumps).saturating_sub(3).min(3)
            }),
        ),
        (
            "all of those and my losers and short points",
            Box::new(|q, t, _| {
                let keys = match t.key_cards { 11 => 0, 0..=3 => 1, 4 => 2, _ => 3 };
                let own = (usize::from(q.losers) / 7).min(3) * 2 + (q.own[index("short points (halves)")] as usize / 5).min(1);
                (((keys * 4 + usize::from(t.kind)) * 4 + usize::from(t.group)) * 4 + usize::from(q.trumps).saturating_sub(3).min(3)) * 8 + own
            }),
        ),
    ];
    for (label, split) in &splits {
        println!("ROW {label:<42} {:+.2}% of the entropy", residual(&data, &w, tricks, split.as_ref()));
    }
}

/// Candidate counts, from the weights they give to named parts.
fn named(weights: &[(&str, f64)]) -> [f64; NF] {
    let mut w = [0.0; NF];
    for &(n, x) in weights {
        w[index(n)] = x;
    }
    w
}

/// Several counts, for both slams, with rules for key cards and controls.
#[test]
#[ignore = "needs PURE_DATA"]
fn compare_slam_counts() {
    let mut data = unrestricted();
    let candidates: Vec<(&str, [f64; NF])> = vec![
        ("points", named(&[])),
        ("+ key cards told (3 each)", named(&[("partner's key cards, as told", 3.0)])),
        ("+ trumps beyond three (1 each)", named(&[("partner's key cards, as told", 3.0), ("partner's trumps beyond three", 1.0)])),
        ("+ short points (half)", named(&[("partner's key cards, as told", 3.0), ("partner's trumps beyond three", 1.0), ("short points (halves)", 0.5)])),
        ("+ unprotected honours (-1/2)", named(&[("partner's key cards, as told", 3.0), ("partner's trumps beyond three", 1.0), ("short points (halves)", 0.5), ("unprotected honours", -0.5)])),
        ("+ controls told (2.5 each)", named(&[("partner's key cards, as told", 3.0), ("partner's trumps beyond three", 1.0), ("short points (halves)", 0.5), ("unprotected honours", -0.5), ("partner's side controls, as told", 2.5)])),
        ("+ own first-round controls (1 each)", named(&[("partner's key cards, as told", 3.0), ("partner's trumps beyond three", 1.0), ("short points (halves)", 0.5), ("unprotected honours", -0.5), ("partner's side controls, as told", 2.5), ("side suits with first-round control", 1.0)])),
    ];
    let subsets: [(&str, TellingTest); 3] = [
        ("every input", Box::new(|_| true)),
        ("key cards told", Box::new(|t| t.key_cards != 11)),
        ("controls told", Box::new(|t| t.control_total != 11)),
    ];
    for (gates, label) in [((-1, -1), "no rules"), ((3, 1), "rules")] {
        (data.key_gate, data.control_gate) = gates;
        for (subset, keep) in &subsets {
            let mut first: Option<Imps> = None;
            let mut last: Option<Imps> = None;
            for (name, w) in &candidates {
                let i = data.imps_detail(w, keep.as_ref());
                println!(
                    "ROW {label:<8} {subset:<15} {name:<38} {:+.4} IMPs an input (vs points {}; vs the last {}), small at {:.0}%, grand at {:.0}%, slam in {:.1}%",
                    i.gain,
                    first.as_ref().map_or("-".to_string(), |f| i.over(f)),
                    last.as_ref().map_or("-".to_string(), |l| i.over(l)),
                    100.0 * i.cutoffs.0,
                    100.0 * i.cutoffs.1,
                    100.0 * i.bid
                );
                first = first.or(Some(Imps { gain: i.gain, cutoffs: i.cutoffs, bid: i.bid, total: i.total, by_sub: i.by_sub.clone(), curve6: Vec::new(), curve7: Vec::new() }));
                last = Some(i);
            }
        }
    }
}

/// The human-sized counts: the weights of a few parts, in halves, tuned for
/// each slam, with the rules for key cards and controls.
#[test]
#[ignore = "needs PURE_DATA"]
fn tune_human_counts() {
    let mut data = data();
    let rule = std::env::var("PTS_RULE").unwrap_or_else(|_| "mean".into());
    (data.key_gate, data.control_gate) = (3, 1);
    let parts = [
        "partner's key cards when told (count)",
        "partner's points when key cards are told",
        "short points (halves)",
        "partner's trumps beyond three",
        "short points with an eight-card fit",
        "unprotected honours",
        "partner's side controls when told (count)",
        "partner's points when controls are told",
        "side suits with first-round control",
        "partner's short points when shown (halves)",
        "my honours opposite partner's shown shortness",
        "a splinter is shown",
    ];
    let free: Vec<usize> = parts.iter().map(|&n| index(n)).collect();
    for tricks in [12u8, 13] {
        let start = named(&[
            ("partner's key cards when told (count)", 3.0),
            ("partner's points when key cards are told", -0.375),
            ("short points (halves)", 0.5),
            ("partner's trumps beyond three", 1.0),
            ("unprotected honours", -0.5),
            ("partner's side controls when told (count)", 1.2),
            ("partner's points when controls are told", -0.15),
            ("side suits with first-round control", 0.5),
            ("partner's short points when shown (halves)", 0.25),
            ("my honours opposite partner's shown shortness", -0.5),
        ]);
        let (w, e) = data.tune_to(start, &free, tricks, &[0.5, 0.25]);
        let (gain, (t6, t7), bid) = data.imps_of(&w);
        println!("ROW points as {rule}; {tricks} tricks: {e:.4} bits; {gain:+.4} IMPs an input ({:.0}%, {:.0}%, slam in {:.1}%)   {}", 100.0 * t6, 100.0 * t7, 100.0 * bid, describe(&w, &free));
    }
}

/// What partner has on average for told ranges, to find a rule a player can use.
#[test]
#[ignore = "needs PURE_DATA"]
fn print_partner_points() {
    let records = records_in(&std::env::var("PURE_DATA").unwrap());
    let priors = Priors::new(&records);
    let mine = |hcp: u8| {
        let mut hand = HandValuation::MIN;
        hand.hcp = hcp;
        hand
    };
    println!("ROW partner's mean points; rows are what is told, columns are the seat's points 12 14 16 18 20");
    for (unit, name) in [(0, "high-card points"), (1, "with length points"), (2, "with short points")] {
        println!("ROW -- {name}");
        for (low, high) in [(0, 40), (6, 40), (10, 40), (12, 40), (13, 40), (15, 40), (16, 40), (18, 40), (0, 7), (0, 9), (6, 9), (10, 12), (11, 13), (12, 14), (13, 15), (15, 17), (16, 18), (18, 21), (20, 21)] {
            let cells: Vec<String> = [12u8, 14, 16, 18, 20].iter().map(|&m| format!("{:5.2}", priors.mean(0, &mine(m), Some(Suit::Spades), unit, low, high))).collect();
            println!("ROW {low:>2}-{high:<2} {}", cells.join(" "));
        }
    }
}

/// The parts of the human-sized count, in groups that go in and out together.
const GROUPS: [(&str, &[&str]); 7] = [
    ("key cards told", &["partner's key cards when told (count)", "partner's points when key cards are told"]),
    ("side controls told", &["partner's side controls when told (count)", "partner's points when controls are told"]),
    ("the seat's short points", &["short points (halves)"]),
    ("partner's trumps beyond three", &["partner's trumps beyond three"]),
    ("the seat's unprotected honours", &["unprotected honours"]),
    ("the seat's side first-round controls", &["side suits with first-round control"]),
    ("a splinter shown", &["partner's short points when shown (halves)", "my honours opposite partner's shown shortness", "a splinter is shown"]),
];

/// The start of the tuning of the human count.
fn human_start() -> [f64; NF] {
    named(&[
        ("partner's key cards when told (count)", 3.0),
        ("partner's points when key cards are told", -0.375),
        ("short points (halves)", 0.5),
        ("partner's trumps beyond three", 1.0),
        ("unprotected honours", -0.5),
        ("partner's side controls when told (count)", 1.2),
        ("partner's points when controls are told", -0.15),
        ("side suits with first-round control", 0.5),
        ("partner's short points when shown (halves)", 0.25),
        ("my honours opposite partner's shown shortness", -0.5),
    ])
}

/// What each group of the count is worth: the count tuned without it, against the full count, over every input, with paired errors; and what each rule is worth.
#[test]
#[ignore = "needs PURE_DATA"]
fn what_each_part_is_worth() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let all: Vec<usize> = GROUPS.iter().flat_map(|(_, names)| names.iter().map(|&n| index(n))).collect();
    let (full, e) = data.tune_to(human_start(), &all, 12, &[0.5, 0.25]);
    let base = data.imps_detail(&full, &|_| true);
    println!("ROW the full count: {e:.4} bits, {:+.4} IMPs an input   {}", base.gain, describe(&full, &all));
    for (label, names) in GROUPS {
        let without: Vec<usize> = names.iter().map(|&n| index(n)).collect();
        let mut start = full;
        for &k in &without {
            start[k] = 0.0;
        }
        let rest: Vec<usize> = all.iter().copied().filter(|k| !without.contains(k)).collect();
        let (w, e2) = data.tune_to(start, &rest, 12, &[0.25]);
        let i = data.imps_detail(&w, &|_| true);
        println!("ROW without {label:<38} {e2:.4} bits ({:+.2}%), {} IMPs an input", 100.0 * (e2 - e) / e, i.over(&base));
        if label == "a splinter shown" {
            let splinter = |t: &Told| t.told[10] > 0.5;
            println!("ROW   on the inputs where a splinter is shown: {} IMPs an input without it (the count with it gains {:+.4})", data.imps_detail(&w, &splinter).over(&data.imps_detail(&full, &splinter)), data.imps_detail(&full, &splinter).gain);
        }
    }
    for (label, gates) in [("without the rule for key cards", (-1, 1)), ("without the rule for controls", (3, -1)), ("without either rule", (-1, -1))] {
        (data.key_gate, data.control_gate) = gates;
        let (w, e2) = data.tune_to(full, &all, 12, &[0.25]);
        let i = data.imps_detail(&w, &|_| true);
        println!("ROW {label:<42} {e2:.4} bits ({:+.2}%), {} IMPs an input", 100.0 * (e2 - e) / e, i.over(&base));
    }
}

/// How the rules' thresholds change the entropy and the IMPs.
#[test]
#[ignore = "needs PURE_DATA"]
fn scan_the_rules() {
    let mut data = data();
    let all: Vec<usize> = GROUPS.iter().flat_map(|(_, names)| names.iter().map(|&n| index(n))).collect();
    let w = {
        let (w, _) = data.tune_to(human_start(), &all, 12, &[0.5]);
        w
    };
    for key in [-1, 1, 2, 3, 4] {
        for control in [-1, 0, 1, 2] {
            (data.key_gate, data.control_gate) = (key, control);
            let i = data.imps_detail(&w, &|_| true);
            println!("ROW rules out slam at key cards <= {key}, controls <= {control}: small {:.4} grand {:.4} bits, {:+.4} IMPs an input", data.evaluate(&w, 12, None), data.evaluate(&w, 13, None), i.gain);
        }
    }
}

impl Data {
    /// The weight and the weight of those that made `tricks`, over every
    /// input of the count `w`, by trump class and count.
    fn pooled(&self, w: &[f64; NF], tricks: u8) -> Vec<[f64; 2]> {
        let zero = || vec![[0.0f64; 2]; 6 * 70];
        self.questions
            .par_iter()
            .fold(zero, |mut acc, q| {
                let made = f64::from(u8::from(q.taken >= tricks));
                self.counts(q, w, tricks, |weight, _, length, bin| {
                    let cell = &mut acc[usize::from(length.class) * 70 + bin];
                    cell[0] += f64::from(weight);
                    cell[1] += f64::from(weight) * made;
                });
                acc
            })
            .reduce(zero, |mut a, b| {
                for (x, y) in a.iter_mut().zip(&b) {
                    x[0] += y[0];
                    x[1] += y[1];
                }
                a
            })
    }

    /// For ten buckets of the table's chance, from the other folds: the mean
    /// chance and the share that made, and the weight.
    fn calibration(&self, w: &[f64; NF], tricks: u8, keep: &(dyn Fn(&Told) -> bool + Sync)) -> Vec<[f64; 3]> {
        let chances = self.chances(w, tricks);
        let zero = || vec![[0.0f64; 3]; 10];
        self.questions
            .par_iter()
            .fold(zero, |mut acc, q| {
                let made = f64::from(u8::from(q.taken >= tricks));
                self.counts(q, w, tricks, |weight, told, length, bin| {
                    if !keep(told) {
                        return;
                    }
                    let p = chances[usize::from(q.fold) * 420 + usize::from(length.class) * 70 + bin];
                    let cell = &mut acc[((p * 10.0) as usize).min(9)];
                    let weight = f64::from(weight);
                    cell[0] += weight * p;
                    cell[1] += weight * made;
                    cell[2] += weight;
                });
                acc
            })
            .reduce(zero, |mut a, b| {
                for (x, y) in a.iter_mut().zip(&b) {
                    for k in 0..3 {
                        x[k] += y[k];
                    }
                }
                a
            })
    }
}

/// The final counts: their tables, calibration, stability and information.
#[test]
#[ignore = "needs PURE_DATA"]
fn final_slam_counts() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let w = final_weights();
    for tricks in [12u8, 13] {
        let (loss, share) = {
            let pooled = data.pooled(&w, tricks);
            let (n, m) = pooled.iter().fold((0.0, 0.0), |(n, m), c| (n + c[0], m + c[1]));
            let p = m / n;
            let h0 = -(p * p.log2() + (1.0 - p) * (1.0 - p).log2());
            let h = data.evaluate(&w, tricks, None);
            (h, (h0 - h) / h0)
        };
        let folds: Vec<String> = (0..4).map(|f| format!("{:.4}", data.evaluate(&w, tricks, Some(f)))).collect();
        println!("ROW {tricks} tricks: {loss:.4} bits an input (folds {}), {:.1}% of the {:.0}% make rate's entropy explained", folds.join(" "), 100.0 * share, 0.0);
        println!("ROW calibration of {tricks} tricks (predicted, made, weight):");
        for c in data.calibration(&w, tricks, &|_| true) {
            if c[2] > 0.0 {
                println!("ROW   {:.3} {:.3} {:.4}", c[0] / c[2], c[1] / c[2], c[2]);
            }
        }
        let pooled = data.pooled(&w, tricks);
        println!("ROW chance of {tricks} tricks by count (columns: 6 or fewer, 7, 8, 9, 10 or more trumps together)");
        for bin in (20..50).rev() {
            let cells: Vec<String> = (0..6).map(|class| { let c = pooled[class * 70 + bin]; if c[0] > 0.002 { format!("{:4.0}%", 100.0 * c[1] / c[0]) } else { "    -".into() } }).collect();
            println!("ROW {bin:>3} {}", cells.join(" "));
        }
    }
}

/// The count the report gives, in the weights of [`NF`].
fn final_weights() -> [f64; NF] {
    if std::env::var("NOTRUMP").is_ok() {
        return named(&[("partner's key cards when told (count)", 3.0), ("partner's points when key cards are told", -0.375), ("length points", 0.75), ("aces", 0.75)]);
    }
    named(&[
        ("partner's key cards when told (count)", 3.0),
        ("partner's points when key cards are told", -0.375),
        ("short points (halves)", 0.5),
        ("partner's trumps beyond three", 1.5),
        ("unprotected honours", -0.5),
        ("partner's side controls when told (count)", 1.5),
        ("partner's points when controls are told", -0.125),
        ("side suits with first-round control", 1.0),
    ])
}

/// The human-sized count at notrump, tuned for each slam.
#[test]
#[ignore = "needs PURE_DATA and NOTRUMP"]
fn tune_notrump_counts() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let groups: [(&str, &[&str]); 5] = [
        ("key cards (aces) told", &["partner's key cards when told (count)", "partner's points when key cards are told"]),
        ("the seat's length points", &["length points"]),
        ("the seat's aces", &["aces"]),
        ("side controls told", &["partner's side controls when told (count)", "partner's points when controls are told"]),
        ("the seat's unprotected honours", &["unprotected honours"]),
    ];
    let all: Vec<usize> = groups.iter().flat_map(|(_, names)| names.iter().map(|&n| index(n))).collect();
    let start = named(&[("partner's key cards when told (count)", 3.0), ("partner's points when key cards are told", -0.375), ("length points", 0.75), ("aces", 1.0), ("partner's side controls when told (count)", 1.5), ("partner's points when controls are told", -0.1), ("unprotected honours", -0.25)]);
    for tricks in [12u8, 13] {
        let (full, e) = data.tune_to(start, &all, tricks, &[0.5, 0.25]);
        let base = data.imps_detail(&full, &|_| true);
        println!("ROW notrump {tricks} tricks, full count: {e:.4} bits, {:+.4} IMPs an input   {}", base.gain, describe(&full, &all));
        for (label, names) in groups {
            let without: Vec<usize> = names.iter().map(|&n| index(n)).collect();
            let mut st = full;
            for &k in &without {
                st[k] = 0.0;
            }
            let rest: Vec<usize> = all.iter().copied().filter(|k| !without.contains(k)).collect();
            let (w, e2) = data.tune_to(st, &rest, tricks, &[0.25]);
            println!("ROW   without {label:<34} {e2:.4} bits ({:+.2}%), {} IMPs an input", 100.0 * (e2 - e) / e, data.imps_detail(&w, &|_| true).over(&base));
        }
    }
}

/// Simpler forms of the suit count against the full one, on every input.
#[test]
#[ignore = "needs PURE_DATA"]
fn simpler_forms_of_the_count() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let all: Vec<usize> = GROUPS.iter().flat_map(|(_, names)| names.iter().map(|&n| index(n))).collect();
    let (tuned, _) = data.tune_to(final_weights(), &all, 12, &[0.25]);
    let rounded = final_weights();
    let drop = |from: &[f64; NF], names: &[&str]| -> [f64; NF] {
        let mut w = *from;
        for &n in names {
            w[index(n)] = 0.0;
        }
        w
    };
    let controls = ["partner's side controls when told (count)", "partner's points when controls are told"];
    let no_controls = drop(&rounded, &controls);
    let no_unprotected = drop(&no_controls, &["unprotected honours"]);
    let no_own_controls = drop(&no_unprotected, &["side suits with first-round control"]);
    let no_trumps = drop(&no_own_controls, &["partner's trumps beyond three"]);
    let no_keys = drop(&no_trumps, &["partner's key cards when told (count)", "partner's points when key cards are told"]);
    let forms: Vec<(&str, [f64; NF], (i16, i16))> = vec![
        ("tuned to a quarter", tuned, (3, 1)),
        ("rounded (the report's)", rounded, (3, 1)),
        ("today's own-hand parts only (no told cards)", old_parts(), (3, 1)),
        ("without controls told and its rule", no_controls, (3, -1)),
        ("and without unprotected honours", no_unprotected, (3, -1)),
        ("and without my side first-round controls", no_own_controls, (3, -1)),
        ("and without partner's trumps beyond three", no_trumps, (3, -1)),
        ("and without key cards (points and short points)", no_keys, (3, -1)),
    ];
    let mut base: Option<Imps> = None;
    for (label, w, gates) in forms {
        (data.key_gate, data.control_gate) = gates;
        let i = data.imps_detail(&w, &|_| true);
        println!("ROW {label:<50} small {:.4} grand {:.4} bits, {:+.4} IMPs an input ({} vs the report's)", data.evaluate(&w, 12, None), data.evaluate(&w, 13, None), i.gain, base.as_ref().map_or("-".into(), |b| i.over(b)));
        if label.starts_with("rounded") {
            base = Some(i);
        }
    }
}

/// The count's calibration inside each way of telling, and how far the
/// weights tuned on half of the deals do on the other half.
#[test]
#[ignore = "needs PURE_DATA"]
fn checks_of_the_final_count() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let w = final_weights();
    let groups: [(&str, TellingTest); 8] = [
        ("nothing told of points", Box::new(|t| t.group == 0)),
        ("high-card points told", Box::new(|t| t.group == 1)),
        ("with length points told", Box::new(|t| t.group == 2)),
        ("with short points told", Box::new(|t| t.group == 3)),
        ("key cards told", Box::new(|t| t.key_cards != 11)),
        ("controls told", Box::new(|t| t.control_total != 11)),
        ("neither told", Box::new(|t| t.key_cards == 11 && t.control_total == 11)),
        ("open range (x+)", Box::new(|t| t.kind == 1)),
    ];
    for tricks in [12u8, 13] {
        println!("ROW {tricks} tricks, by way of telling: mean predicted, share made, weight");
        for (label, keep) in &groups {
            let cal = data.calibration(&w, tricks, keep.as_ref());
            let (weight, predicted, made) = cal.iter().fold((0.0, 0.0, 0.0), |(n, p, m), c| (n + c[2], p + c[0], m + c[1]));
            // The mean absolute gap between predicted and made, over the buckets, weighted.
            let gap: f64 = cal.iter().filter(|c| c[2] > 0.0).map(|c| (c[0] / c[2] - c[1] / c[2]).abs() * c[2]).sum::<f64>() / weight;
            println!("ROW   {label:<28} {:.4} {:.4}  mean gap in a tenth of the chances {:.4}  weight {weight:.0}", predicted / weight, made / weight, gap);
        }
    }
    // Weights tuned on deals of folds 0 and 1 only, scored on folds 2 and 3, against those tuned there.
    let all: Vec<usize> = GROUPS.iter().flat_map(|(_, names)| names.iter().map(|&n| index(n))).collect();
    data.tune_folds = [true, true, false, false];
    let (first, _) = data.tune_to(human_start(), &all, 12, &[0.5, 0.25]);
    data.tune_folds = [false, false, true, true];
    let (second, _) = data.tune_to(human_start(), &all, 12, &[0.5, 0.25]);
    data.tune_folds = [true; 4];
    let score = |w: &[f64; NF], folds: [usize; 2]| (data.evaluate(w, 12, Some(folds[0])) + data.evaluate(w, 12, Some(folds[1]))) / 2.0;
    println!("ROW weights tuned on folds 0 and 1: {}", describe(&first, &all));
    println!("ROW weights tuned on folds 2 and 3: {}", describe(&second, &all));
    println!("ROW small slam bits on folds 2 and 3: tuned on 0 and 1 {:.4}, tuned on 2 and 3 {:.4}, the report's {:.4}", score(&first, [2, 3]), score(&second, [2, 3]), score(&w, [2, 3]));
    println!("ROW small slam bits on folds 0 and 1: tuned on 2 and 3 {:.4}, tuned on 0 and 1 {:.4}, the report's {:.4}", score(&second, [0, 1]), score(&first, [0, 1]), score(&w, [0, 1]));
}

/// How much of the outcome's entropy each stage of the count explains.
#[test]
#[ignore = "needs PURE_DATA"]
fn information_ladder() {
    let mut data = data();
    let final_w = final_weights();
    let short_only = named(&[("short points (halves)", 0.5)]);
    for tricks in [12u8, 13] {
        let (key, control) = if tricks == 12 { (3, 1) } else { (4, 1) };
        let _ = (key, control);
        (data.key_gate, data.control_gate) = (-1, -1);
        let pooled = data.pooled(&[0.0; NF], tricks);
        let (n, m) = pooled.iter().fold((0.0, 0.0), |(n, m), c| (n + c[0], m + c[1]));
        let p = m / n;
        let h0 = -(p * p.log2() + (1.0 - p) * (1.0 - p).log2());
        println!("ROW {tricks} tricks: {:.1}% of the contested inputs make; entropy with no table {h0:.4} bits", 100.0 * p);
        let stages: [(&str, [f64; NF], (i16, i16)); 5] = [
            ("points (own and partner's estimate) and trump class", [0.0; NF], (-1, -1)),
            ("+ the rules for key cards and controls", [0.0; NF], (3, 1)),
            ("+ short points", short_only, (3, 1)),
            ("the report's count without told cards", old_parts_like(), (3, 1)),
            ("the report's count", final_w, (3, 1)),
        ];
        for (label, w, gates) in stages {
            (data.key_gate, data.control_gate) = gates;
            let h = data.evaluate(&w, tricks, None);
            println!("ROW   {label:<55} {h:.4} bits, {:.1}% of the entropy explained", 100.0 * (h0 - h) / h0);
        }
    }
}

/// The report's count with no told cards: the parts that need only the seat's own hand and the trumps.
fn old_parts_like() -> [f64; NF] {
    named(&[("short points (halves)", 0.5), ("partner's trumps beyond three", 1.5), ("unprotected honours", -0.5), ("side suits with first-round control", 1.0)])
}

/// The tables of the count, as a rise that never falls with the count (pooling adjacent counts that break it), one line for each cell.
#[test]
#[ignore = "needs PURE_DATA"]
fn export_tables() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let w = final_weights();
    for tricks in [12u8, 13] {
        let pooled = data.pooled(&w, tricks);
        for class in 0..6 {
            // Pool adjacent violators over the counts that have any weight.
            let mut blocks: Vec<(f64, f64, usize, usize)> = Vec::new();
            for bin in 1..70 {
                let [n, m] = pooled[class * 70 + bin];
                if n <= 0.0 {
                    continue;
                }
                blocks.push((n, m, bin, bin));
                while blocks.len() > 1 {
                    let (b, a) = (blocks[blocks.len() - 1], blocks[blocks.len() - 2]);
                    if a.1 / a.0 > b.1 / b.0 {
                        blocks.truncate(blocks.len() - 2);
                        blocks.push((a.0 + b.0, a.1 + b.1, a.2, b.3));
                    } else {
                        break;
                    }
                }
            }
            for (n, m, lo, hi) in blocks {
                for bin in lo..=hi {
                    let cell = pooled[class * 70 + bin];
                    if cell[0] > 0.0 {
                        println!("ROW TAB {tricks} {class} {bin} {:.4} {:.1} {:.4}", m / n, cell[0], cell[1] / cell[0]);
                    }
                }
            }
        }
    }
}

/// What the cutoffs for bidding slams are worth in IMPs, for the report's count.
#[test]
#[ignore = "needs PURE_DATA"]
fn cutoffs_of_the_final_count() {
    let mut data = data();
    (data.key_gate, data.control_gate) = (3, 1);
    let i = data.imps_detail(&final_weights(), &|_| true);
    println!("ROW best: {:+.4} IMPs an input, small slam at {:.0}% and grand at {:.0}%, a slam in {:.1}% of inputs", i.gain, 100.0 * i.cutoffs.0, 100.0 * i.cutoffs.1, 100.0 * i.bid);
    println!("ROW small slam bid at least at (chance, IMPs an input; no grand): {}", i.curve6.iter().enumerate().map(|(t, g)| format!("{}%: {g:+.4}", t * 5)).collect::<Vec<_>>().join(", "));
    println!("ROW grand slam bid at least at (chance, IMPs an input): {}", i.curve7.iter().enumerate().map(|(t, g)| format!("{}%: {g:+.4}", t * 5)).collect::<Vec<_>>().join(", "));
}

/// The score of an undoubled contract: not vulnerable as [`crate::ai::knowledge::score`] has it, or vulnerable.
pub(super) fn score_by(vulnerable: bool, level: usize, strain: Option<Suit>, tricks: usize) -> i32 {
    if !vulnerable {
        return crate::ai::knowledge::score(level, strain, false, tricks);
    }
    let need = level + 6;
    if tricks < need {
        return -100 * (need - tricks) as i32;
    }
    let per = if matches!(strain, None | Some(Suit::Hearts | Suit::Spades)) { 30 } else { 20 };
    let contracted = per * level as i32 + if strain.is_none() { 10 } else { 0 };
    contracted + (tricks - need) as i32 * per + if contracted >= 100 { 500 } else { 50 } + match level { 6 => 750, 7 => 1500, _ => 0 }
}
