//! The slam count of an optimal convention: what partner should tell in K
//! messages for the seat to decide on slam, and the chance of slam given the
//! seat's hand and the message (`robot/slam-convention-plan.md`).
//!
//! Partner, the sender, sees its own hand and sends one of K messages; the
//! seat, the receiver, sees its own hand and the message and chooses game, a
//! small slam or a grand slam.  The receiver's chances are probits with an
//! intercept for each message, fitted on the other folds of the deals than
//! the one it decides on, and it decides by expected IMPs.  The sender's
//! convention is thresholds on a statistic of its hand, searched for the
//! largest average gain over game, J.  Nothing is aggregated: J is a plain
//! average over the cases as the deals hold them.
//!
//! This first part is the narrowest restriction: notrump, partner tells only
//! its high-card points, and the seat counts only its own.  The ignored tests
//! need `PURE_DATA`, the deals solved from before the opening lead:
//! `PURE_DATA=target/slam-dd/dd-80k.jsonl cargo test -p robot --release notrump_points_convention -- --ignored --nocapture`.

use super::{density, normal};
use crate::ai::datagen::{records_in, Record, SEATS};
use crate::Seat;
use bridge_deck::{HandValuation, Suit};
use rayon::prelude::*;

/// The contracts that the seat chooses among: game, a small slam, a grand slam.
const LEVELS: [usize; 3] = [3, 6, 7];

/// What both partners know before slam is explored.
#[derive(Clone, Copy, Debug)]
struct Context {
    /// The fewest high-card points of each hand.
    min_hcp: u8,
    /// Whether both hands are balanced (4-3-3-3, 4-4-3-2 or 5-3-3-2).
    balanced: bool,
    vulnerable: bool,
}

impl Context {
    fn from_env() -> Context {
        let var = |name: &str| std::env::var(name).ok();
        Context {
            min_hcp: var("MIN_HCP").map_or(11, |n| n.parse().unwrap()),
            balanced: var("BALANCED").is_some_and(|b| b != "0"),
            vulnerable: var("VUL").is_some_and(|v| v != "0"),
        }
    }

    fn holds(&self, hand: &HandValuation) -> bool {
        hand.hcp >= self.min_hcp && (!self.balanced || balanced(hand))
    }
}

fn balanced(hand: &HandValuation) -> bool {
    let lengths = Suit::ALL.map(|suit| hand.length[suit]);
    lengths.iter().all(|&n| n >= 2) && lengths.iter().filter(|&&n| n == 2).count() <= 1
}

/// The score of our side for `level` in `strain` taking `tricks`, undoubled.
fn score(vulnerable: bool, level: usize, strain: Option<Suit>, tricks: usize) -> i32 {
    super::inputs::score_by(vulnerable, level, strain, tricks)
}

/// One decision: the seat's hand, partner's, and what each contract gains
/// over game, in IMPs averaged over the two declarers.
struct Case {
    fold: usize,
    mine: HandValuation,
    partner: HandValuation,
    /// Whether each declarer takes 12 tricks, and 13, as 0, ½ or 1.
    makes: [f64; 2],
    gain: [f64; 3],
}

/// The folds by seed: the published deals are 0, 2, 3 and 4 mod 5.
const FOLDS: usize = 5;

fn cases(records: &[Record], context: Context, strain: Option<Suit>) -> Vec<Case> {
    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
    records
        .par_iter()
        .flat_map_iter(|record| {
            let mut out = Vec::new();
            for me in SEATS {
                let partner: Seat = me + 2;
                let (Some(a), Some(b)) = (record.solved(me), record.solved(partner)) else { continue };
                let (mine, theirs) = (record.hands[me].values(), record.hands[partner].values());
                if !context.holds(&mine) || !context.holds(&theirs) {
                    continue;
                }
                let tricks = [a[s] as usize, b[s] as usize];
                let gain = LEVELS.map(|level| {
                    tricks
                        .iter()
                        .map(|&t| f64::from(crate::ai::knowledge::imps(score(context.vulnerable, level, strain, t) - score(context.vulnerable, 3, strain, t))))
                        .sum::<f64>()
                        / 2.0
                });
                let makes = [12, 13].map(|need| tricks.iter().filter(|&&t| t >= need).count() as f64 / 2.0);
                out.push(Case { fold: (record.seed % FOLDS as u64) as usize, mine, partner: theirs, makes, gain });
            }
            out
        })
        .collect()
}

/// What the seat gains over game with `tricks`, for each contract.
fn gains(context: Context, strain: Option<Suit>, tricks: usize) -> [f64; 3] {
    LEVELS.map(|level| f64::from(crate::ai::knowledge::imps(score(context.vulnerable, level, strain, tricks) - score(context.vulnerable, 3, strain, tricks))))
}

/// The receiver's model of its chances.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Model {
    /// An intercept for each message and one slope on the seat's points.
    Common,
    /// An intercept and a slope for each message.
    Separate,
    /// No message: the seat sees partner's points, with a slope of their own.
    Sees,
}

/// The seat's points, centred so that the intercepts are moderate.
const CENTRE: f64 = 15.0;

fn parameters(model: Model, k: usize) -> usize {
    match model {
        Model::Common => k + 1,
        Model::Separate => 2 * k,
        Model::Sees => 3,
    }
}

/// The probit's inputs for a case that receives `message`, as (index, value).
fn design(model: Model, k: usize, case: &Case, message: usize) -> Vec<(usize, f64)> {
    let mine = f64::from(case.mine.hcp) - CENTRE;
    match model {
        Model::Common => vec![(message, 1.0), (k, mine)],
        Model::Separate => vec![(message, 1.0), (k + message, mine)],
        Model::Sees => vec![(0, 1.0), (1, mine), (2, f64::from(case.partner.hcp) - CENTRE)],
    }
}

/// A probit fitted by Fisher scoring, with a weak Gaussian prior that keeps
/// the intercept of a message with no slams finite.
fn fit(rows: &[(Vec<(usize, f64)>, f64)], n: usize) -> Vec<f64> {
    const PRIOR: f64 = 0.1;
    let mut w = vec![0.0; n];
    w[0] = -2.0;
    for _ in 0..100 {
        let (grad, info) = rows
            .par_iter()
            .fold(
                || (vec![0.0; n], vec![0.0; n * n]),
                |(mut grad, mut info), (row, y)| {
                    let z: f64 = row.iter().map(|&(i, v)| w[i] * v).sum();
                    let p = normal(z).clamp(1e-15, 1.0 - 1e-15);
                    let d = density(z);
                    let g = (y - p) * d / (p * (1.0 - p));
                    let h = d * d / (p * (1.0 - p));
                    for &(i, u) in row {
                        grad[i] += g * u;
                        for &(j, v) in row {
                            info[i * n + j] += h * u * v;
                        }
                    }
                    (grad, info)
                },
            )
            .reduce(
                || (vec![0.0; n], vec![0.0; n * n]),
                |(mut a, mut b), (c, d)| {
                    a.iter_mut().zip(c).for_each(|(a, c)| *a += c);
                    b.iter_mut().zip(d).for_each(|(b, d)| *b += d);
                    (a, b)
                },
            );
        let mut grad = grad;
        let mut info = info;
        for i in 0..n {
            grad[i] -= PRIOR * w[i];
            info[i * n + i] += PRIOR;
        }
        let step = solve(info, grad, n);
        // Fisher's steps overshoot from far away, so halve one until the
        // likelihood rises.
        let before = likelihood(rows, &w, PRIOR);
        let mut scale = 1.0;
        let tried = loop {
            let tried: Vec<f64> = w.iter().zip(&step).map(|(w, s)| w + scale * s).collect();
            if likelihood(rows, &tried, PRIOR) >= before || scale < 1e-6 {
                break tried;
            }
            scale /= 2.0;
        };
        let biggest = step.iter().fold(0.0f64, |m, s| m.max((scale * s).abs()));
        w = tried;
        if biggest < 1e-9 {
            break;
        }
    }
    w
}

/// The log-likelihood of `rows` with weights `w`, less the prior's penalty.
fn likelihood(rows: &[(Vec<(usize, f64)>, f64)], w: &[f64], prior: f64) -> f64 {
    let fitted: f64 = rows
        .par_iter()
        .map(|(row, y)| {
            let z: f64 = row.iter().map(|&(i, v)| w[i] * v).sum();
            let p = normal(z).clamp(1e-300, 1.0);
            let q = normal(-z).clamp(1e-300, 1.0);
            y * p.ln() + (1.0 - y) * q.ln()
        })
        .sum();
    fitted - prior / 2.0 * w.iter().map(|w| w * w).sum::<f64>()
}

/// Solves `a x = b` by Gaussian elimination with partial pivoting.
fn solve(mut a: Vec<f64>, mut b: Vec<f64>, n: usize) -> Vec<f64> {
    for col in 0..n {
        let pivot = (col..n).max_by(|&i, &j| a[i * n + col].abs().total_cmp(&a[j * n + col].abs())).unwrap();
        if pivot != col {
            for k in 0..n {
                a.swap(col * n + k, pivot * n + k);
            }
            b.swap(col, pivot);
        }
        let d = a[col * n + col];
        for row in col + 1..n {
            let f = a[row * n + col] / d;
            if f != 0.0 {
                for k in col..n {
                    a[row * n + k] -= f * a[col * n + k];
                }
                b[row] -= f * b[col];
            }
        }
    }
    let mut x = vec![0.0; n];
    for row in (0..n).rev() {
        let s: f64 = (row + 1..n).map(|k| a[row * n + k] * x[k]).sum();
        x[row] = (b[row] - s) / a[row * n + row];
    }
    x
}

/// The receiver for one convention: probits for 12 and for 13 tricks.
struct Receiver {
    model: Model,
    k: usize,
    twelve: Vec<f64>,
    thirteen: Vec<f64>,
}

impl Receiver {
    fn new(model: Model, k: usize, cases: &[&Case], messages: &[usize]) -> Receiver {
        let n = parameters(model, k);
        let rows = |which: usize| -> Vec<(Vec<(usize, f64)>, f64)> {
            cases.iter().zip(messages).map(|(case, &m)| (design(model, k, case, m), case.makes[which])).collect()
        };
        Receiver { model, k, twelve: fit(&rows(0), n), thirteen: fit(&rows(1), n) }
    }

    fn chances(&self, case: &Case, message: usize) -> (f64, f64) {
        let row = design(self.model, self.k, case, message);
        let z = |w: &[f64]| row.iter().map(|&(i, v)| w[i] * v).sum::<f64>();
        let twelve = normal(z(&self.twelve));
        (twelve, normal(z(&self.thirteen)).min(twelve))
    }

    /// The contract with the largest expected gain: 0 game, 1 small slam, 2 grand.
    fn decide(&self, gains: &[[f64; 3]; 3], case: &Case, message: usize) -> usize {
        let (twelve, thirteen) = self.chances(case, message);
        let chance = [1.0 - twelve, twelve - thirteen, thirteen];
        (0..3)
            .max_by(|&a, &b| {
                let value = |c: usize| (0..3).map(|t| chance[t] * gains[t][c]).sum::<f64>();
                value(a).total_cmp(&value(b))
            })
            .unwrap()
    }
}

/// The cases and what the seat gains with 11, 12 and 13 tricks.
struct Problem {
    cases: Vec<Case>,
    gains: [[f64; 3]; 3],
}

impl Problem {
    /// J, the gain over game in IMPs per case, out of fold: each fold's
    /// cases are decided by a receiver fitted on the others.
    fn value(&self, model: Model, k: usize, messages: &[usize]) -> f64 {
        let total: f64 = (0..FOLDS)
            .into_par_iter()
            .map(|fold| {
                let (train, test): (Vec<_>, Vec<_>) = self.cases.iter().zip(messages).partition(|(case, _)| case.fold != fold);
                if test.is_empty() {
                    return 0.0;
                }
                let (cases, messages): (Vec<&Case>, Vec<usize>) = train.into_iter().map(|(c, &m)| (c, m)).unzip();
                let receiver = Receiver::new(model, k, &cases, &messages);
                test.iter().map(|(case, &m)| case.gain[receiver.decide(&self.gains, case, m)]).sum::<f64>()
            })
            .sum();
        total / self.cases.len() as f64
    }

    fn messages(&self, thresholds: &[u8]) -> Vec<usize> {
        self.cases.iter().map(|case| thresholds.iter().filter(|&&t| case.partner.hcp >= t).count()).collect()
    }

    fn by_thresholds(&self, model: Model, thresholds: &[u8]) -> f64 {
        self.value(model, thresholds.len() + 1, &self.messages(thresholds))
    }

    /// The best thresholds for `k` messages, by coordinates from `start`.
    fn search(&self, model: Model, start: Vec<u8>, lowest: u8, highest: u8) -> (Vec<u8>, f64) {
        let mut best = start;
        let mut value = self.by_thresholds(model, &best);
        loop {
            let mut moved = false;
            for i in 0..best.len() {
                let low = if i == 0 { lowest } else { best[i - 1] + 1 };
                let high = if i + 1 == best.len() { highest } else { best[i + 1] - 1 };
                let tries: Vec<(u8, f64)> = (low..=high)
                    .into_par_iter()
                    .map(|t| {
                        let mut trial = best.clone();
                        trial[i] = t;
                        (t, self.by_thresholds(model, &trial))
                    })
                    .collect();
                let (t, v) = tries.into_iter().max_by(|a, b| a.1.total_cmp(&b.1)).unwrap();
                if v > value + 1e-12 && t != best[i] {
                    best[i] = t;
                    value = v;
                    moved = true;
                }
            }
            if !moved {
                return (best, value);
            }
        }
    }
}

fn problem() -> Problem {
    let records = records_in(&std::env::var("PURE_DATA").expect("PURE_DATA names the deals, as in target/slam-dd/dd-80k.jsonl"));
    let context = Context::from_env();
    println!("ROW context {context:?}, {} deals", records.len());
    let strain = None;
    Problem { cases: cases(&records, context, strain), gains: [11, 12, 13].map(|t| gains(context, strain, t)) }
}

/// The convention that partner's high-card points alone make, in notrump,
/// for each number of messages.
#[test]
#[ignore = "needs PURE_DATA"]
fn notrump_points_convention() {
    let problem = problem();
    let cases = &problem.cases;
    let n = cases.len() as f64;
    println!("ROW {} cases; 12 tricks {:.4}, 13 tricks {:.4}", cases.len(), cases.iter().map(|c| c.makes[0]).sum::<f64>() / n, cases.iter().map(|c| c.makes[1]).sum::<f64>() / n);
    for total in 22..=40u8 {
        let these: Vec<&Case> = cases.iter().filter(|c| c.mine.hcp + c.partner.hcp == total).collect();
        if !these.is_empty() {
            let m = these.len() as f64;
            println!(
                "ROW combined {total}: {:6} cases, 12 tricks {:.3}, 13 tricks {:.3}, best gain {:+.2}",
                these.len(),
                these.iter().map(|c| c.makes[0]).sum::<f64>() / m,
                these.iter().map(|c| c.makes[1]).sum::<f64>() / m,
                these.iter().map(|c| c.gain.iter().cloned().fold(f64::MIN, f64::max)).sum::<f64>() / m,
            );
        }
    }
    let oracle = cases.iter().map(|c| c.gain.iter().cloned().fold(f64::MIN, f64::max)).sum::<f64>() / n;
    let sees = problem.value(Model::Sees, 1, &vec![0; cases.len()]);
    let every: Vec<usize> = cases.iter().map(|c| usize::from(c.partner.hcp)).collect();
    let exact = problem.value(Model::Common, 41, &every);
    println!("ROW bounds: best contract {oracle:+.4}, sees partner's points (probit in both) {sees:+.4}, a message for every point count {exact:+.4}");
    let lowest = cases.iter().map(|c| c.partner.hcp).min().unwrap() + 1;
    let highest = cases.iter().map(|c| c.partner.hcp).max().unwrap();
    let mut sorted: Vec<u8> = cases.iter().map(|c| c.partner.hcp).collect();
    sorted.sort_unstable();
    for k in [1, 2, 3, 4, 6, 8, 12] {
        for model in [Model::Common, Model::Separate] {
            if k == 1 && model == Model::Separate {
                continue;
            }
            // Start from quantiles of partner's points, and from quantiles of the upper half.
            let starts: Vec<Vec<u8>> = [0.0, 0.5]
                .iter()
                .map(|&from| {
                    let mut t: Vec<u8> = (1..k)
                        .map(|i| sorted[((from + (1.0 - from) * i as f64 / k as f64) * (sorted.len() - 1) as f64) as usize])
                        .collect();
                    for i in 0..t.len() {
                        let floor = if i == 0 { lowest } else { t[i - 1] + 1 };
                        t[i] = t[i].max(floor);
                    }
                    t
                })
                .filter(|t| t.last().is_none_or(|&l| l <= highest))
                .collect();
            let (thresholds, value) = starts
                .into_iter()
                .map(|start| problem.search(model, start, lowest, highest))
                .max_by(|a, b| a.1.total_cmp(&b.1))
                .unwrap();
            println!("ROW K {k:2} {model:?}: J {value:+.4} IMPs a case, partner's points from {thresholds:?}");
            if model == Model::Common {
                report(&problem, &thresholds);
            }
        }
    }
}

/// The receiver of a convention fitted on all the cases: what each message
/// adds to the seat's points, and the seat's points at which it bids slam.
fn report(problem: &Problem, thresholds: &[u8]) {
    let k = thresholds.len() + 1;
    let messages = problem.messages(thresholds);
    let all: Vec<&Case> = problem.cases.iter().collect();
    let receiver = Receiver::new(Model::Common, k, &all, &messages);
    let slope = receiver.twelve[k];
    for message in 0..k {
        let these: Vec<&Case> = problem.cases.iter().zip(&messages).filter(|(_, &m)| m == message).map(|(c, _)| c).collect();
        let mean = these.iter().map(|c| f64::from(c.partner.hcp)).sum::<f64>() / these.len() as f64;
        // The seat's points where each contract starts to be chosen.
        let mut starts = Vec::new();
        let mut last = 0;
        for mine in 0..=40u8 {
            let mut hand = HandValuation::MIN;
            hand.hcp = mine;
            let case = Case { fold: 0, mine: hand, partner: hand, makes: [0.0; 2], gain: [0.0; 3] };
            let choice = receiver.decide(&problem.gains, &case, message);
            if choice != last {
                starts.push(format!("{} from {mine}", ["game", "6NT", "7NT"][choice]));
                last = choice;
            }
        }
        println!(
            "ROW   message {message}: {} cases, partner's mean {mean:.2}; adds {:+.2} points (12 tricks; 13: {:+.2}); {}",
            these.len(),
            receiver.twelve[message] / slope,
            receiver.thirteen[message] / receiver.thirteen[k],
            starts.join(", ")
        );
    }
    println!("ROW   slopes: 12 tricks {slope:.3}, 13 tricks {:.3} a point", receiver.thirteen[k]);
}
