//! A trial: the chance of a contract straight from a seat's own hand and what
//! the calls have shown of the others, with no hands dealt for partner.  What
//! has not been shown adds nothing of its own; the levels' intercepts and the
//! weight on a seat's own cards carry what partner holds on average.
//!
//! For each kind of contract it is a probit with one weight for each feature
//! and an intercept for each number of tricks, fitted by maximum likelihood to
//! moments of the training deals' auctions.

use super::fit::{slam_chances, solve};
use super::*;
use crate::ai::datagen::{records, Record, STRAINS};
use bridge_deck::HandValuation;
use rayon::prelude::*;

/// How many features a kind of contract has at most.
const F: usize = 30;
/// The fewest tricks a question asks for.
const FIRST: usize = 7;
/// The numbers of tricks asked about: [`FIRST`] to 13.
const LEVELS: usize = 14 - FIRST;
/// The parameters of a kind: the weights, then the intercepts.
const N: usize = F + LEVELS;

/// Bounds on a hand.
pub(super) type Bounds = (HandValuation, HandValuation);

/// What a seat knows: its own hand, and the bounds on the others.
pub(super) struct Seen {
    pub(super) mine: HandValuation,
    pub(super) partner: Bounds,
    pub(super) left: Bounds,
    pub(super) right: Bounds,
}

/// The average of a hand's high-card points between `lo` and `hi`, when
/// `mean` is the average of all the hands it might be: they spread about it
/// much as a normal curve with a deviation of 4.
fn average(lo: u8, hi: u8, mean: f64) -> f64 {
    let (sum, weights) = (lo..=hi).fold((0.0, 0.0), |(sum, weights), points| {
        let weight = (-(f64::from(points) - mean).powi(2) / 32.0).exp();
        (sum + weight * f64::from(points), weights + weight)
    });
    if weights > 1e-12 {
        sum / weights
    } else {
        f64::from(lo)
    }
}

/// The features of a contract in `strain` that our side declares or not, as
/// `seen`.
fn features(seen: &Seen, strain: Option<Suit>, ours: bool) -> [f64; F] {
    let (mine, (min, max), left, right) = (&seen.mine, &seen.partner, &seen.left, &seen.right);
    let n = f64::from;
    let own = n(mine.hcp);
    let most = |hand: &Bounds| n(hand.1.hcp.min(hand.1.lhcp));
    // Partner's points: the average of a hand's within what partner has
    // shown, narrowed by what the others have.  A length point is taken as
    // one above high cards, and short points as two.
    let hi = most(&seen.partner).min(40.0 - own - n(left.0.hcp) - n(right.0.hcp)).max(0.0);
    let lo = n(min.hcp).max(n(min.lhcp) - 1.0).max(n(min.shcp) - 2.0).max(40.0 - own - most(left) - most(right)).clamp(0.0, hi);
    let theirs_in_all = average(lo as u8, hi as u8, (40.0 - own) / 3.0);
    let mut f = vec![own, theirs_in_all];

    // The aces that partner is known to have or lack, beyond what those
    // points would hold, and the suits that partner controls and I do not.
    let unshown = f64::from(4 - mine.aces) * theirs_in_all / (40.0 - own).max(1.0);
    let keys = |bound: &HandValuation| strain.map(|t| bound.keycards[t]);
    let fewest = Suit::ALL.into_iter().map(|s| min.ace_in_suit[s]).sum::<u8>().max(min.aces).max(keys(min).map_or(0, |k| k.saturating_sub(1)));
    let most_aces = max.aces.min(keys(max).unwrap_or(4)).min(4 - mine.aces).max(fewest);
    f.push(unshown.clamp(f64::from(fewest), f64::from(most_aces)) - unshown);
    let covered = Suit::ALL.into_iter().filter(|&s| Some(s) != strain && mine.ace_in_suit[s] == 0 && min.first_round_control[s] > 0).count();
    f.push(covered as f64);

    let aces = n(mine.aces);
    let side = || Suit::ALL.into_iter().filter(move |&s| Some(s) != strain);
    let sum = |value: &dyn Fn(Suit) -> f64| side().map(value).sum::<f64>();
    let unprotected = sum(&|s| n(mine.unprotected_in_suit[s]));
    let long = sum(&|s| (n(mine.length[s]) - 4.0).max(0.0));
    let partner_long = sum(&|s| (n(min.length[s]) - 3.0).max(0.0));
    let in_partners = sum(&|s| if min.length[s] >= 4 { n(mine.hcp_in_suit[s]) } else { 0.0 });
    let in_theirs = sum(&|s| if left.0.length[s].max(right.0.length[s]) >= 4 { n(mine.hcp_in_suit[s]) } else { 0.0 });
    f.extend([aces, unprotected, long, partner_long, in_partners, in_theirs]);

    // The cards of a suit that partner has, taken as a third of those that I
    // lack, within what has been shown.
    let partners = |s: Suit| {
        let unshown = 13.0 - n(mine.length[s]);
        let hi = n(max.length[s]).min(unshown - n(left.0.length[s]) - n(right.0.length[s])).max(0.0);
        (unshown / 3.0).clamp(n(min.length[s]).min(hi), hi)
    };
    // Our suits of eight cards or more, theirs, their longest, and the suits
    // they have shown that I do not stop.
    let our_fits = sum(&|s| (n(mine.length[s]) + partners(s) - 7.0).max(0.0));
    let their_fits = sum(&|s| (13.0 - n(mine.length[s]) - partners(s) - 7.0).max(0.0));
    let their_longest = side().map(|s| 13.0 - n(mine.length[s]) - partners(s)).fold(0.0, f64::max);
    let unstopped = sum(&|s| {
        let shown = left.0.length[s].max(right.0.length[s]) >= 4;
        let stopped = mine.ace_in_suit[s] > 0 || (mine.king_in_suit[s] > 0 && mine.length[s] >= 2) || (mine.queen_in_suit[s] > 0 && mine.length[s] >= 3);
        f64::from(u8::from(shown && !stopped))
    });
    f.extend([our_fits, their_fits, their_longest, unstopped]);

    if let Some(trumps) = strain {
        let m = n(mine.length[trumps]);
        let theirs = n(left.0.length[trumps]) + n(right.0.length[trumps]);
        let phi = n(max.length[trumps]).min(13.0 - m - theirs).max(0.0);
        let plo = n(min.length[trumps]).min(phi);
        let pexp = ((13.0 - m) / 3.0).clamp(plo, phi);
        let short = |holder: u8, length: u8| f64::from(short_halves(holder.into(), length.into())) / 2.0;
        let my_short = sum(&|s| short(mine.length[trumps], mine.length[s]));
        let shown_short = sum(&|s| if max.length[s] <= 2 { short(pexp.round() as u8, max.length[s]) } else { 0.0 });
        // My honours below the ace where partner has shown a singleton or
        // void, and my ace there.
        let wasted = sum(&|s| if max.length[s] <= 1 { n(mine.hcp_in_suit[s] - 4 * mine.ace_in_suit[s]) } else { 0.0 });
        let ace_short = sum(&|s| if max.length[s] == 1 { n(mine.ace_in_suit[s]) } else { 0.0 });
        f.extend([
            m,
            plo,
            pexp,
            (m + pexp - 7.0).max(0.0),
            (m + pexp - 9.0).max(0.0),
            theirs,
            n(mine.hcp_in_suit[trumps]),
            n(min.hcp_in_suit[trumps]),
            my_short,
            if ours { shown_short } else { 0.0 },
            wasted,
            ace_short,
        ]);
    }
    let mut out = [0.0; F];
    out[..f.len()].copy_from_slice(&f);
    out
}

/// The fitted weights and intercepts of each [`kind`].
pub(super) struct Direct([[f64; N]; 4]);

/// One question set: a kind, its features, and the tricks taken.
struct Row {
    kind: usize,
    x: [f64; F],
    taken: usize,
}

impl Direct {
    /// The chance of `tricks` or more, from 7 to 13.
    pub(super) fn chance(&self, seen: &Seen, strain: Option<Suit>, ours: bool, tricks: usize) -> f64 {
        let beta = &self.0[kind(strain.is_none(), ours)];
        let x = features(seen, strain, ours);
        normal(x.iter().zip(beta).map(|(x, b)| x * b).sum::<f64>() + beta[F + tricks - FIRST])
    }

    /// Fits each kind to `rows` by Fisher scoring, halving a step until the
    /// likelihood rises.
    fn fit(rows: &[Row]) -> Direct {
        let mut out = [[0.0; N]; 4];
        for (k, beta) in out.iter_mut().enumerate() {
            let rows: Vec<&Row> = rows.iter().filter(|r| r.kind == k).collect();
            // The log likelihood, its gradient and its expected curvature.
            let measure = |beta: &[f64; N]| {
                let zero = || (0.0, vec![0.0; N], vec![0.0; N * N]);
                rows.par_chunks(2000)
                    .map(|chunk| {
                        let (mut ll, mut g, mut h) = zero();
                        for row in chunk {
                            let base: f64 = row.x.iter().zip(beta).map(|(x, b)| x * b).sum();
                            for level in 0..LEVELS {
                                let z = base + beta[F + level];
                                let p = normal(z).clamp(1e-12, 1.0 - 1e-12);
                                let y = f64::from(u8::from(row.taken >= level + FIRST));
                                ll += y * p.ln() + (1.0 - y) * (1.0 - p).ln();
                                let d = density(z);
                                let (slope, weight) = (d * (y - p) / (p * (1.0 - p)), d * d / (p * (1.0 - p)));
                                let mut at: Vec<(usize, f64)> = row.x.iter().enumerate().filter(|(_, &x)| x != 0.0).map(|(i, &x)| (i, x)).collect();
                                at.push((F + level, 1.0));
                                for &(i, xi) in &at {
                                    g[i] += slope * xi;
                                    for &(j, xj) in &at {
                                        h[i * N + j] += weight * xi * xj;
                                    }
                                }
                            }
                        }
                        (ll, g, h)
                    })
                    .reduce(zero, |mut a, b| {
                        a.0 += b.0;
                        a.1.iter_mut().zip(b.1).for_each(|(a, b)| *a += b);
                        a.2.iter_mut().zip(b.2).for_each(|(a, b)| *a += b);
                        a
                    })
            };
            let (mut ll, mut g, mut h) = measure(beta);
            for _ in 0..60 {
                for i in 0..N {
                    h[i * N + i] += 1e-3;
                }
                let step = solve(h.clone(), g.clone(), N);
                let mut scale = 1.0;
                let better = loop {
                    let mut next = *beta;
                    next.iter_mut().zip(&step).for_each(|(b, s)| *b += scale * s);
                    let measured = measure(&next);
                    if measured.0 > ll || scale < 1e-4 {
                        break (next, measured);
                    }
                    scale /= 2.0;
                };
                let gain = better.1 .0 - ll;
                if gain <= 0.0 {
                    break;
                }
                *beta = better.0;
                (ll, g, h) = better.1;
                if gain < 1e-7 * ll.abs() {
                    break;
                }
            }
        }
        Direct(out)
    }
}

/// A moment of the auction of `record`, as in `score_two_stage_formula`.
fn moment(record: &Record) -> (crate::Seat, Knowledge) {
    use rand::{Rng, SeedableRng};
    let calls = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x7ac1).gen_range(0..record.auction.len() - 3);
    let seat = record.dealer + calls;
    (seat, Knowledge::new(record.system.table(), record.dealer, &record.auction[..calls], seat, record.hands[seat]))
}

/// What a seat knows when facts of partner's hand are told it at random,
/// whatever the hand is, so that the fit learns what each is worth, even one
/// that the data's auctions seldom show.
fn told(mine: HandValuation, real: HandValuation, rng: &mut impl rand::Rng) -> Seen {
    let any = (HandValuation::MIN, HandValuation::MAX);
    let (mut min, mut max) = any;
    if rng.gen_bool(0.8) {
        min.hcp = real.hcp.saturating_sub(rng.gen_range(0..=4));
        if rng.gen_bool(0.6) {
            max.hcp = real.hcp + rng.gen_range(0..=4);
        }
    }
    for suit in Suit::ALL {
        if rng.gen_bool(0.25) {
            min.length[suit] = rng.gen_range(0..=real.length[suit]);
        }
        if rng.gen_bool(0.15) {
            max.length[suit] = real.length[suit] + rng.gen_range(0..=1);
        }
        if rng.gen_bool(0.1) {
            (min.first_round_control[suit], max.first_round_control[suit]) = (real.first_round_control[suit], real.first_round_control[suit]);
        }
    }
    if rng.gen_bool(0.2) {
        (min.aces, max.aces) = (real.aces, real.aces);
    }
    Seen { mine, partner: (min, max), left: any, right: any }
}

fn seen(knowledge: &Knowledge) -> Seen {
    Seen { mine: knowledge.hand.values(), partner: knowledge.partner, left: knowledge.left, right: knowledge.right }
}

/// Fits [`Direct`] to up to `count` training deals: of each, a moment of its
/// auction, and a seat told facts of partner's hand at random ([`told`]).
pub(super) fn train(records: &[Record], count: usize) -> Direct {
    let rows: Vec<Row> = records
        .par_iter()
        .filter(|r| !r.is_test())
        .take_any(count)
        .flat_map_iter(|record| {
            use rand::SeedableRng;
            let (seat, knowledge) = moment(record);
            let mut rng = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x701d);
            let other = seat + 1;
            let random = told(record.hands[other].values(), record.hands[other + 2].values(), &mut rng);
            let mut rows = Vec::new();
            for (seat, seen) in [(seat, seen(&knowledge)), (other, random)] {
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        rows.push(Row {
                            kind: kind(strain.is_none(), declarer.ours()),
                            x: features(&seen, strain, declarer.ours()),
                            taken: usize::from(record.tricks(declarer.seat(seat))[s]),
                        });
                    }
                }
            }
            rows
        })
        .collect();
    Direct::fit(&rows)
}

/// What a model's chances come to: the log loss of the contracts to game and
/// of 12 and 13 tricks, by kind, and what deciding on game and slam by them
/// gains.
#[derive(Clone, Copy, Default)]
struct Tally {
    loss: [[(f64, f64); 4]; 2],
    imps: [(f64, f64); 2],
}

/// Scores [`Direct`] against the count averaged over 200 hands dealt for
/// partner to fit the same bounds, and against partner's real hand, on a
/// moment of each of `SHOWN_TEST` (5000) test deals, for every declarer,
/// strain and number of tricks from 7.  Fitted to `SHOWN_TRAIN` (20,000)
/// training deals.
#[test]
#[ignore = "fits and deals for minutes"]
fn score_shown_count() {
    use crate::ai::knowledge::{imps, score};
    use rand::SeedableRng;
    let var = |name: &str, default: usize| std::env::var(name).map_or(default, |v| v.parse().unwrap());
    let (to_fit, to_score) = (var("SHOWN_TRAIN", 20_000), var("SHOWN_TEST", 5000));
    let started = std::time::Instant::now();
    let records = records();
    let direct = train(&records, to_fit);
    println!("fitted in {:.0} s", started.elapsed().as_secs_f64());
    let training: Vec<&Record> = records.iter().filter(|r| !r.is_test()).collect();
    let slam = slam_chances(&training);
    const NAMES: [&str; 3] = ["sample hands", "shown limits", "real hand"];
    let tallies = records
        .par_iter()
        .filter(|r| r.is_test())
        .take_any(to_score)
        .map(|record| {
            let (seat, knowledge) = moment(record);
            let seen = seen(&knowledge);
            let mut rng = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x2_57a9e);
            let partners: Vec<Knowledge> = knowledge.deals(&mut rng, 200).iter().map(|d| Knowledge::exact(knowledge.hand, d[2])).collect();
            let real = Knowledge::exact(knowledge.hand, record.hands[seat + 2]);
            let mut tallies = [Tally::default(); NAMES.len()];
            for declarer in Declarer::ALL {
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    let ours = declarer.ours();
                    let taken = usize::from(record.tricks(declarer.seat(seat))[s]);
                    let game = game_tricks(strain);
                    let formula = |partner: &Knowledge, tricks: usize| {
                        if tricks <= game {
                            chance_of_making(Counting::Whole, Play::DoubleDummy, partner, strain, declarer, tricks).unwrap()
                        } else {
                            let count = whole_count(&partner.hand.values(), &partner.partner.0, strain, ours);
                            slam(count, ours, partner.trumps(strain, declarer), tricks)
                        }
                    };
                    let chances: Vec<[f64; 3]> = (FIRST..=13)
                        .map(|tricks| {
                            let dealt = partners.iter().map(|p| formula(p, tricks)).sum::<f64>() / partners.len().max(1) as f64;
                            [dealt, direct.chance(&seen, strain, ours, tricks), formula(&real, tricks)]
                        })
                        .collect();
                    if partners.is_empty() {
                        continue;
                    }
                    for (model, tally) in tallies.iter_mut().enumerate() {
                        for tricks in FIRST..=13 {
                            let high = match tricks {
                                12.. => 1,
                                t if t <= game => 0,
                                _ => continue,
                            };
                            let (p, made) = (chances[tricks - FIRST][model].clamp(1e-6, 1.0 - 1e-6), taken >= tricks);
                            let loss = &mut tally.loss[high][kind(strain.is_none(), ours)];
                            loss.0 -= if made { p.ln() } else { (1.0 - p).ln() };
                            loss.1 += 1.0;
                        }
                        if declarer == Declarer::Me {
                            // Game rather than one short of it at 45%, and a
                            // small slam rather than game at 50%.
                            let level = game - 6;
                            for (slam_decision, (tricks, bid, rest, threshold)) in [(game, level, level - 1, 0.45), (12, 6, level, 0.5)].into_iter().enumerate() {
                                let gained = if chances[tricks - FIRST][model] >= threshold {
                                    f64::from(imps(score(bid, strain, false, taken) - score(rest, strain, false, taken)))
                                } else {
                                    0.0
                                };
                                tally.imps[slam_decision].0 += gained;
                                tally.imps[slam_decision].1 += 1.0;
                            }
                        }
                    }
                }
            }
            tallies
        })
        .reduce(
            || [Tally::default(); NAMES.len()],
            |mut a, b| {
                for (a, b) in a.iter_mut().zip(b) {
                    for (a, b) in a.loss.iter_mut().flatten().zip(b.loss.iter().flatten()) {
                        *a = (a.0 + b.0, a.1 + b.1);
                    }
                    for (a, b) in a.imps.iter_mut().zip(b.imps) {
                        *a = (a.0 + b.0, a.1 + b.1);
                    }
                }
                a
            },
        );
    println!("{:>34} {}", "", NAMES.map(|n| format!("{n:>13}")).join(""));
    for (high, levels) in ["7 tricks to game", "12 and 13 tricks"].into_iter().enumerate() {
        for (k, name) in KINDS.into_iter().enumerate() {
            let cells = tallies.map(|t| format!("{:>13.4}", t.loss[high][k].0 / t.loss[high][k].1));
            println!("log loss, {levels}, {name:<22} {}", cells.join(""));
        }
    }
    for (i, name) in ["game", "small slam"].into_iter().enumerate() {
        let cells = tallies.map(|t| format!("{:>13.1}", 1000.0 * t.imps[i].0 / t.imps[i].1));
        println!("IMPs per 1000 decisions on {name:<18} {}", cells.join(""));
    }
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}
