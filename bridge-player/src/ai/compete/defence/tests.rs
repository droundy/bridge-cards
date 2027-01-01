use crate::Tables;
use super::*;
use crate::ai::points_formula::density;
use crate::ai::datagen::{records, table_auction, Record, STRAINS};
use crate::{BiddingSystem, Seat};
use rayon::prelude::*;

/// A position of a robot auction in which the opponents' contract of game or
/// more stands and it is the seat's call: what the defence counts, the
/// least and most that the calls let partner hold, and the tricks that their
/// declarer takes in double dummy.
#[derive(Clone, Debug)]
struct Position {
    kind: Kind,
    /// The seat's suit high card points in their trumps, or high-card points
    /// at notrump.
    own: f64,
    quick: f64,
    partner: f64,
    least: f64,
    most: f64,
    /// Partner's long-card points beyond the high-card points, where partner's
    /// calls bound only the points with the long cards.
    long: Option<u8>,
    need: usize,
    tricks: usize,
    test: bool,
}

/// The last contract of `bids` from `dealer`, and its declarer: the first of
/// its side to name its strain.
fn contract_of(bids: &[Bid], dealer: Seat) -> Option<(Bid, Seat)> {
    let last = bids.iter().rposition(|b| b.is_contract())?;
    let contract = bids[last];
    let side = dealer + last;
    let first = (0..=last).find(|&i| (dealer + i == side || dealer + i == side + 2) && bids[i].level().is_some() && trump(bids[i]) == trump(contract))?;
    Some((contract, dealer + first))
}

/// The positions of `record`, bid by its system's table as it is now.
fn positions(record: &Record, table: &Convention) -> Vec<Position> {
    let auction = table_auction(table, record.hands, record.dealer);
    let mut found = Vec::new();
    for i in 1..auction.len() {
        let history = &auction[..i];
        let Some((contract, declarer)) = contract_of(history, record.dealer) else { continue };
        let seat = record.dealer + i;
        if declarer == seat || declarer == seat + 2 {
            continue;
        }
        let Some(kind) = Kind::of(contract) else { continue };
        let strain = trump(contract);
        let Some(solved) = record.solved(declarer) else { continue };
        let s = STRAINS.iter().position(|&x| x == strain).unwrap();
        let (mine, partner) = (record.hands[seat].values(), record.hands[seat + 2].values());
        let mut shown = [3, 2, 1, 0].map(|back| table.shown_bounds(history, back));
        within_forty(&mut shown);
        let promised = shown[1].0;
        found.push(Position {
            kind,
            own: own_defence(&mine, strain, 0.0),
            quick: f64::from(quick_tricks(&mine, strain)),
            partner: f64::from(partner.hcp),
            least: partner_least(&shown, &mine),
            most: partner_most(&shown, &mine),
            long: (promised.lhcp > promised.hcp).then(|| partner.lhcp - partner.hcp),
            need: contract.level().unwrap() + 6,
            tricks: usize::from(solved[s]),
            test: record.is_test(),
        });
    }
    found
}

/// The fitted parameters: the lines and widths of each kind, and the weights
/// of partner's points and of the quick tricks.
#[derive(Clone, Debug)]
struct Fit {
    lines: [([f64; 4], f64); 4],
    partner: f64,
    quick: f64,
}

impl Fit {
    fn defence(&self, p: &Position, partner: f64) -> f64 {
        p.own + self.quick * p.quick + self.partner * partner
    }

    /// The log-likelihood of `positions` a question, each position asking
    /// whether they take each number of tricks from the contract down to
    /// three down.
    fn log_likelihood(&self, positions: &[Position]) -> f64 {
        let mut total = 0.0;
        for p in positions {
            let (lines, width) = &self.lines[p.kind as usize];
            let d = self.defence(p, p.partner);
            for (down, line) in lines.iter().enumerate() {
                let chance = normal((line - d) / width).clamp(1e-12, 1.0 - 1e-12);
                total += if p.tricks + down >= p.need { chance.ln() } else { (1.0 - chance).ln() };
            }
        }
        total / (4 * positions.len()) as f64
    }
}

/// The parameters in order: the 16 lines, the 4 inverse widths, partner's
/// weight and the quick tricks' weight.
const PARAMETERS: usize = 22;

/// Solves `a x = b` for a square `a` of size `n`, by Gaussian elimination with
/// partial pivoting.
fn solve(mut a: Vec<f64>, mut b: Vec<f64>, n: usize) -> Vec<f64> {
    for col in 0..n {
        let pivot = (col..n).max_by(|&i, &j| a[i * n + col].abs().total_cmp(&a[j * n + col].abs())).unwrap();
        for k in 0..n {
            a.swap(col * n + k, pivot * n + k);
        }
        b.swap(col, pivot);
        for row in col + 1..n {
            let factor = a[row * n + col] / a[col * n + col];
            for k in col..n {
                a[row * n + k] -= factor * a[col * n + k];
            }
            b[row] -= factor * b[col];
        }
    }
    let mut x = vec![0.0; n];
    for row in (0..n).rev() {
        let rest: f64 = (row + 1..n).map(|k| a[row * n + k] * x[k]).sum();
        x[row] = (b[row] - rest) / a[row * n + row];
    }
    x
}

/// Fits the lines and widths, and the weights unless `fixed`, by maximum
/// likelihood: Fisher scoring, with the step halved until the likelihood
/// rises.
fn fit(positions: &[Position], start: Fit, fixed: bool) -> Fit {
    let pack = |f: &Fit| -> Vec<f64> {
        let mut x: Vec<f64> = f.lines.iter().flat_map(|(l, _)| l.iter().copied()).collect();
        x.extend(f.lines.iter().map(|(_, w)| 1.0 / w));
        x.extend([f.partner, f.quick]);
        x
    };
    let unpack = |x: &[f64]| -> Fit {
        let lines = std::array::from_fn(|k| (std::array::from_fn(|j| x[4 * k + j]), 1.0 / x[16 + k]));
        Fit { lines, partner: x[20], quick: x[21] }
    };
    let n = if fixed { PARAMETERS - 2 } else { PARAMETERS };
    let mut current = start;
    let mut likelihood = current.log_likelihood(positions);
    for _ in 0..100 {
        let x = pack(&current);
        let (score, info) = positions
            .par_iter()
            .fold(
                || (vec![0.0; n], vec![0.0; n * n]),
                |(mut score, mut info), p| {
                    let k = p.kind as usize;
                    let r = x[16 + k];
                    let d = p.own + x[21] * p.quick + x[20] * p.partner;
                    for down in 0..4 {
                        let line = x[4 * k + down];
                        let z = r * (line - d);
                        let chance = normal(z).clamp(1e-12, 1.0 - 1e-12);
                        let phi = density(z);
                        let y = if p.tricks + down >= p.need { 1.0 } else { 0.0 };
                        let g = (y - chance) * phi / (chance * (1.0 - chance));
                        let w = phi * phi / (chance * (1.0 - chance));
                        let mut jac: Vec<(usize, f64)> = vec![(4 * k + down, r), (16 + k, line - d)];
                        if !fixed {
                            jac.extend([(20, -r * p.partner), (21, -r * p.quick)]);
                        }
                        for &(i, ji) in &jac {
                            score[i] += g * ji;
                            for &(j, jj) in &jac {
                                info[i * n + j] += w * ji * jj;
                            }
                        }
                    }
                    (score, info)
                },
            )
            .reduce(
                || (vec![0.0; n], vec![0.0; n * n]),
                |(mut s, mut i), (s2, i2)| {
                    s.iter_mut().zip(s2).for_each(|(a, b)| *a += b);
                    i.iter_mut().zip(i2).for_each(|(a, b)| *a += b);
                    (s, i)
                },
            );
        let step = solve(info, score, n);
        let mut scale = 1.0;
        let mut improved = false;
        for _ in 0..30 {
            let mut y = x.clone();
            for (yi, si) in y.iter_mut().zip(&step) {
                *yi += scale * si;
            }
            let candidate = unpack(&y);
            let l = candidate.log_likelihood(positions);
            if l > likelihood {
                improved = l - likelihood > 1e-10;
                (current, likelihood) = (candidate, l);
                break;
            }
            scale /= 2.0;
        }
        if !improved {
            break;
        }
    }
    current
}

/// How well `fit` predicts that the contract makes, on `positions`, counting
/// partner at `partner` of each: by tenths of the chance, the positions, the
/// chance and how often it made.
fn calibration(name: &str, fit: &Fit, positions: &[Position], partner: impl Fn(&Position) -> f64) {
    println!("  {name}:");
    let predicted: Vec<(f64, bool)> = positions
        .iter()
        .map(|p| {
            let (lines, width) = &fit.lines[p.kind as usize];
            (normal((lines[0] - fit.defence(p, partner(p))) / width), p.tricks >= p.need)
        })
        .collect();
    for tenth in 0..10 {
        let (low, high) = (tenth as f64 / 10.0, (tenth + 1) as f64 / 10.0);
        let bucket: Vec<&(f64, bool)> = predicted.iter().filter(|(c, _)| *c >= low && (*c < high || tenth == 9)).collect();
        if bucket.is_empty() {
            continue;
        }
        let n = bucket.len() as f64;
        println!(
            "    predicted {:>3.0}–{:>3.0}%: {:>6} positions, predicted {:>3.0}%, made {:>3.0}%",
            100.0 * low,
            100.0 * high,
            bucket.len(),
            100.0 * bucket.iter().map(|(c, _)| c).sum::<f64>() / n,
            100.0 * bucket.iter().filter(|(_, m)| *m).count() as f64 / n
        );
    }
}

/// Fits the weights of partner's points and of the quick tricks, and the
/// lines and widths of [`LINES`], on the positions of the robots' auctions of
/// the data's deals that are not test deals, at most `DEFENCE_DEALS` of them;
/// then rounds the weights to halves and fits the lines again, and prints
/// [`LINES`] to paste.  On the test deals it prints how well the chance that
/// the contract makes matches double dummy, with partner's points as dealt,
/// and at the least and the most that the calls let partner hold; and the
/// long-card points of partner's hand where the calls bound only those, for
/// [`LONG_POINTS`].
#[test]
#[ignore = "bids tens of thousands of deals"]
fn fit_defence_points() {
    let deals: usize = std::env::var("DEFENCE_DEALS").map_or(40_000, |d| d.parse().unwrap());
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>)> = BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect();
    let started = std::time::Instant::now();
    let records: Vec<Record> = records().into_iter().take(deals).collect();
    let all: Vec<Position> = records.par_iter().flat_map(|r| positions(r, &tables.iter().find(|(s, _)| *s == r.system).unwrap().1)).collect();
    let (test, train): (Vec<Position>, Vec<Position>) = all.into_iter().partition(|p| p.test);
    println!("{} deals in {:.0} s: {} positions to fit, {} to test", records.len(), started.elapsed().as_secs_f64(), train.len(), test.len());
    for kind in Kind::ALL {
        let these: Vec<&Position> = train.iter().filter(|p| p.kind == kind).collect();
        let made = these.iter().filter(|p| p.tricks >= p.need).count();
        println!("  {kind:?}: {} positions, made {:.0}%", these.len(), 100.0 * made as f64 / these.len().max(1) as f64);
    }
    let start = Fit { lines: std::array::from_fn(|_| ([16.0, 20.0, 24.0, 28.0], 4.0)), partner: 1.0, quick: 0.0 };
    let free = fit(&train, start, false);
    println!("free: partner {:.3}, quick tricks {:.3}, log-likelihood {:.5} a question", free.partner, free.quick, free.log_likelihood(&train));
    for (kind, (lines, width)) in Kind::ALL.iter().zip(&free.lines) {
        println!("  {kind:?}: lines {lines:.2?}, width {width:.2}");
    }
    let round = |x: f64| (2.0 * x).round() / 2.0;
    let rounded = fit(&train, Fit { partner: round(free.partner), quick: round(free.quick), ..free.clone() }, true);
    println!("rounded: partner {}, quick tricks {}, log-likelihood {:.5} a question", rounded.partner, rounded.quick, rounded.log_likelihood(&train));
    let lines: Vec<String> = rounded.lines.iter().map(|(l, w)| format!("([{:.1}, {:.1}, {:.1}, {:.1}], {:.2})", l[0], l[1], l[2], l[3], w)).collect();
    println!("pub(crate) const LINES: [([f64; 4], f64); 4] = [{}];", lines.join(", "));
    println!("test log-likelihood {:.5} a question, free {:.5}", rounded.log_likelihood(&test), free.log_likelihood(&test));
    println!("on the test deals, the chance that their contract makes:");
    calibration("partner as dealt", &rounded, &test, |p| p.partner);
    calibration("partner at the least shown (doubling)", &rounded, &test, |p| p.least);
    calibration("partner at the most shown (sacrificing)", &rounded, &test, |p| p.most);
    let mut long: Vec<u8> = train.iter().filter_map(|p| p.long).collect();
    long.sort_unstable();
    if !long.is_empty() {
        let at = |q: f64| long[((long.len() - 1) as f64 * q).round() as usize];
        println!("partner's long-card points where the calls bound only those ({}): median {}, 75% {}, 90% {}, 95% {}", long.len(), at(0.5), at(0.75), at(0.9), at(0.95));
    }
    let shortfall = test.iter().filter(|p| p.partner < p.least).count();
    let excess = test.iter().filter(|p| p.partner > p.most).count();
    println!("partner below the least: {shortfall} of {}, above the most: {excess}", test.len());
}
