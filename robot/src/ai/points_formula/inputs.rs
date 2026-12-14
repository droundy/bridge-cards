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
const PARTNER: [&str; 5] = ["partner's points (beyond 1 each)", "partner's aces", "partner's kings", "partner's losers", "partner's length points"];

/// The weights of the count, in order: each of [`OWN`], each of [`PARTNER`],
/// and partner's trumps beyond three.
const NF: usize = NO + PARTNER.len() + 1;

/// The name of the weight `k`.
fn name(k: usize) -> &'static str {
    match k {
        k if k < NO => OWN[k],
        k if k < NF - 1 => PARTNER[k - NO],
        _ => "partner's trumps beyond three",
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
const STATS: usize = 5;
const VALUES: usize = 42;

fn units_of(hand: &HandValuation) -> [usize; UNITS] {
    [hand.hcp, hand.lhcp, hand.shcp].map(|v| usize::from(v).min(40))
}

/// A statistic of partner's hand, and the key of the seat's hand it is
/// conditioned on.
fn stat(partner: &HandValuation, s: usize) -> f64 {
    match s {
        0 => f64::from(partner.hcp),
        1 => f64::from(partner.aces),
        2 => f64::from(partner.kings),
        3 => f64::from(partner.nltc2),
        _ => f64::from(partner.lhcp - partner.hcp),
    }
}

fn key(mine: &HandValuation, s: usize) -> usize {
    usize::from(match s {
        1 => mine.aces,
        2 => mine.kings,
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
        let mut cells = vec![(0.0f64, 0.0f64); STATS * KEYS * UNITS * VALUES];
        let mut prior = vec![(0.0f64, 0.0f64); STATS * KEYS];
        let mut lengths = vec![[0.0f64; 14]; 14];
        for record in records {
            for me in SEATS {
                let (mine, partner) = (record.hands[me].values(), record.hands[me + 2].values());
                let units = units_of(&partner);
                for s in 0..STATS {
                    let (k, x) = (key(&mine, s), stat(&partner, s));
                    prior[s * KEYS + k].0 += 1.0;
                    prior[s * KEYS + k].1 += x;
                    for (u, &v) in units.iter().enumerate() {
                        let cell = &mut cells[((s * KEYS + k) * UNITS + u) * VALUES + v + 1];
                        cell.0 += 1.0;
                        cell.1 += x;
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
    fn mean(&self, s: usize, mine: &HandValuation, unit: usize, low: usize, high: usize) -> f64 {
        let k = key(mine, s);
        let base = ((s * KEYS + k) * UNITS + unit) * VALUES;
        let ((n1, x1), (n0, x0)) = (self.prefix[base + high + 1], self.prefix[base + low]);
        if n1 - n0 >= 30.0 {
            (x1 - x0) / (n1 - n0)
        } else if s == 0 {
            self.prior[k].max(low as f64)
        } else {
            self.prior[s * KEYS + k]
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
}

/// One way of telling partner's trumps.
struct Length {
    weight: f32,
    /// The trump class, 0 to 4 for 6 to 10 trumps together.
    class: u8,
    /// Partner's mean trumps beyond three.
    beyond: f32,
}

/// A deal, a seat and a trump suit: the seat's own features, the tricks that
/// its side takes there, and every input that is true of the deal.
struct Question {
    suit: Suit,
    points: f32,
    own: [f32; NO],
    taken: u8,
    fold: u8,
    told: Vec<Told>,
    lengths: Vec<Length>,
}

struct Data {
    questions: Vec<Question>,
}

/// The cells of a table of chances: by fold, trump class and count.
const CELLS: usize = 4 * 5 * 70;

impl Data {
    fn new(records: &[crate::ai::datagen::Record], seats: usize) -> Data {
        let priors = Priors::new(records);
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
                        let Some(trumps) = strain else { continue };
                        let amounts = amounts(&mine, &mine, &HandValuation::MAX, strain, true);
                        let n = mine.length[trumps];
                        let length_points = f32::from(mine.lhcp - mine.hcp);
                        let in_trumps = f32::from(n.saturating_sub(4));
                        let side = || Suit::ALL.into_iter().filter(move |&suit| suit != trumps);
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
                            f32::from(mine.keycards[trumps]),
                            f32::from(mine.ace_in_suit[trumps] + mine.king_in_suit[trumps] + mine.queen_in_suit[trumps]),
                            f32::from(mine.hcp_in_suit[trumps]),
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
                        for u in 0..UNITS {
                            let v = real[u];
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
                        for (g, low, high) in ranges {
                            let u = g.saturating_sub(1);
                            let mean = std::array::from_fn(|s| priors.mean(s, &mine, u, low, high) as f32);
                            // Only the contested inputs are kept: where the points partner is expected to have make slam possible.
                            if f64::from(mine.hcp) + f64::from(mean[0]) < 26.0 {
                                continue;
                            }
                            told.push(Told { weight: 1.0 / (4.0 * counts[g] as f32), mean });
                        }
                        let lengths: Vec<Length> = {
                            let ok: Vec<u8> = LENGTHS.iter().copied().filter(|&c| c <= partner.length[trumps]).collect();
                            ok.iter()
                                .map(|&c| {
                                    let l = priors.trumps(n, c);
                                    Length { weight: 1.0 / ok.len() as f32, class: ((f64::from(n) + l).round().clamp(6.0, 10.0) as u8) - 6, beyond: (l - 3.0).max(0.0) as f32 }
                                })
                                .collect()
                        };
                        if told.is_empty() {
                            continue;
                        }
                        out.push(Question { suit: trumps, points: f32::from(mine.hcp), own, taken: taken[s], fold: (index % 4) as u8, told, lengths });
                    }
                }
                out
            })
            .collect();
        Data { questions }
    }

    /// The count of an input.
    fn counts(q: &Question, w: &[f64; NF], mut each: impl FnMut(f32, &Told, &Length, usize)) {
        let base = f64::from(q.points) + (0..NO).map(|k| w[k] * f64::from(q.own[k])).sum::<f64>();
        for told in &q.told {
            let add = f64::from(told.mean[0]) + (0..PARTNER.len()).map(|k| w[NO + k] * f64::from(told.mean[k])).sum::<f64>();
            for length in &q.lengths {
                let count = base + add + w[NF - 1] * f64::from(length.beyond);
                each(told.weight * length.weight, told, length, count.round().clamp(0.0, 69.0) as usize);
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
                Data::counts(q, w, |weight, _, length, bin| {
                    let cell = &mut acc[usize::from(q.fold) * 350 + usize::from(length.class) * 70 + bin];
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
                let (f, rest) = (i / 350, i % 350);
                let (n, m) = (0..4).filter(|&g| g != f).fold((0.0, 0.0), |(n, m), g| (n + table[g * 350 + rest][0], m + table[g * 350 + rest][1]));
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
            .filter(|q| fold.map_or(true, |f| usize::from(q.fold) == f))
            .map(|q| {
                let made = q.taken >= tricks;
                let (mut loss, mut total) = (0.0f64, 0.0f64);
                Data::counts(q, w, |weight, _, length, bin| {
                    let p = chances[usize::from(q.fold) * 350 + usize::from(length.class) * 70 + bin];
                    loss -= f64::from(weight) * if made { p.ln() } else { (1.0 - p).ln() };
                    total += f64::from(weight);
                });
                (loss, total)
            })
            .reduce(|| (0.0, 0.0), |a, b| (a.0 + b.0, a.1 + b.1));
        loss / weight / std::f64::consts::LN_2
    }

    /// The IMPs a deal gains from bidding slam by the chances of the count
    /// `w`, over stopping in game: the best the chances' cutoffs for bidding
    /// a small slam and a grand slam do, with the cutoffs, and how often a
    /// slam is bid.
    fn imps_of(&self, w: &[f64; NF]) -> (f64, (f64, f64), f64) {
        use crate::ai::knowledge::{imps, score};
        let (c12, c13) = (self.chances(w, 12), self.chances(w, 13));
        const B: usize = 20;
        let bucket = |p: f64| ((p * B as f64) as usize).min(B - 1);
        // By the buckets of the chances of 12 and of 13 tricks: the weight and the IMPs that a small and a grand slam gain over game.
        let cells = self
            .questions
            .par_iter()
            .fold(
                || vec![[0.0f64; 3]; B * B],
                |mut acc, q| {
                    let game = if matches!(q.suit, Suit::Hearts | Suit::Spades) { 4 } else { 5 };
                    let taken = usize::from(q.taken);
                    let base = score(game, Some(q.suit), false, taken);
                    let (g6, g7) = (f64::from(imps(score(6, Some(q.suit), false, taken) - base)), f64::from(imps(score(7, Some(q.suit), false, taken) - base)));
                    Data::counts(q, w, |weight, _, length, bin| {
                        let i = (usize::from(q.fold) * 350 + usize::from(length.class) * 70) + bin;
                        let cell = &mut acc[bucket(c12[i]) * B + bucket(c13[i])];
                        let weight = f64::from(weight);
                        cell[0] += weight;
                        cell[1] += weight * g6;
                        cell[2] += weight * g7;
                    });
                    acc
                },
            )
            .reduce(
                || vec![[0.0f64; 3]; B * B],
                |mut a, b| {
                    for (x, y) in a.iter_mut().zip(&b) {
                        for k in 0..3 {
                            x[k] += y[k];
                        }
                    }
                    a
                },
            );
        let total: f64 = cells.iter().map(|c| c[0]).sum();
        let mut best = (f64::MIN, (0.0, 0.0), 0.0);
        for t6 in 0..=B {
            for t7 in 0..=B {
                let (mut gain, mut bid) = (0.0, 0.0);
                for (i, cell) in cells.iter().enumerate() {
                    let (i12, i13) = (i / B, i % B);
                    if i13 >= t7 && t7 < B {
                        gain += cell[2];
                        bid += cell[0];
                    } else if i12 >= t6 && t6 < B {
                        gain += cell[1];
                        bid += cell[0];
                    }
                }
                if gain > best.0 {
                    best = (gain, (t6 as f64 / B as f64, t7 as f64 / B as f64), bid);
                }
            }
        }
        (best.0 / total, best.1, best.2 / total)
    }

    /// The weights of `free` moved a step at a time from `w` while they
    /// lower the loss.
    fn tune(&self, mut w: [f64; NF], free: &[usize], tricks: u8) -> ([f64; NF], f64) {
        let mut best = self.evaluate(&w, tricks, None);
        for step in [1.0, 0.5, 0.25, 0.125] {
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
    let records = records_in(&std::env::var("PURE_DATA").expect("PURE_DATA names the deals, as in target/slam-dd/dd-*.jsonl"));
    let seats = std::env::var("SEATS_PER_DEAL").map_or(1, |n| n.parse().unwrap());
    Data::new(&records, seats)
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
            if best.as_ref().map_or(true, |b| e < b.2) {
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
    (w[index("short points (halves)")], w[index("unprotected honours")], w[NF - 1]) = (0.5, -0.5, 0.62);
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
