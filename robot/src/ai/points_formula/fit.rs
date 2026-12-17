//! The points formula fitted to the double-dummy data by maximum likelihood:
//! the lines and widths of [`WHOLE`], the [`WEIGHTS`] of the count's parts
//! when they are left free, what each part is worth to the fit, and the
//! points that real play costs.  The ignored
//! test [`fit_points_formula`] does it all and prints the numbers beside
//! those the formula uses, so that a change to the formula, a new part or a
//! new rule for one, is weighed by refitting.
//!
//! The chance that a contract of `k` tricks makes is
//!
//! ```text
//! P(make) = Φ((count − line_k) / width),   count = points + Σ weight × amount,
//! ```
//!
//! with a line for each level and a width for each column of a [`Table`]
//! (whose side declares, and its trumps or notrump), and the weights of
//! [`WEIGHTS`] by the kind of question.  The high-card points are the unit,
//! so they have no weight of their own.  The log-likelihood is fitted by
//! Fisher scoring: a Newton step with the expected curvature, which for a
//! probit is positive, and a step halved until the likelihood rises.  With
//! the weights fixed the fit is a probit regression in each column, whose
//! log-likelihood is concave in the lines and the inverse width, so it has
//! one best answer.

use super::losers::fewest_quick_losers;
use super::*;
use bridge_deck::HandValuation;
use crate::ai::fitting::mean_and_error;
use crate::Seat;
use crate::ai::datagen::{best_lead_records, published_records, records, records_in, Record, SEATS, STRAINS};
use rayon::prelude::*;
use std::collections::HashMap;

/// A fit with every weight left as it is.
const FIXED: [[bool; PARTS]; 4] = [[false; PARTS]; 4];

/// The weights of the count that the sheet gives a player who does not know
/// partner's trumps: [`WEIGHTS`] without them, with [`UNSHOWN_TRUMPS`] points
/// in their place.
const UNSHOWN: [[f64; PARTS]; 4] = {
    let mut weights = WEIGHTS;
    (weights[0][Part::PartnerTrumps as usize], weights[0][Part::PartnerShort as usize]) = (0.0, 0.0);
    weights
};

/// The columns of a [`Table`], in the order of [`Table::columns_mut`]: our
/// side's suits by its trumps (6 or fewer to 10 or more), theirs by theirs,
/// then notrump for ours and for theirs.  Each is whether our side declares,
/// and the trumps.
const COLUMNS: [(bool, Option<usize>); 12] = [
    (true, Some(6)),
    (true, Some(7)),
    (true, Some(8)),
    (true, Some(9)),
    (true, Some(10)),
    (false, Some(6)),
    (false, Some(7)),
    (false, Some(8)),
    (false, Some(9)),
    (false, Some(10)),
    (true, None),
    (false, None),
];

/// The column of [`COLUMNS`] for `fit` trumps (`None` at notrump), our side
/// declaring if `ours`.
fn column(ours: bool, fit: Option<usize>) -> usize {
    let fit = fit.map(|fit| fit.clamp(6, 10));
    COLUMNS.iter().position(|&c| c == (ours, fit)).unwrap()
}

/// How many lines a column has in the fit: one for each number of tricks from
/// [`FEWEST_TRICKS`] to 13, which is more than the formula's [`Table`] has
/// (to its games), so that the lines of slams can be fitted.
const LEVELS: usize = 14 - FEWEST_TRICKS;

/// A [`Table`] with a line for every number of tricks to 13.
type FitTable = Table<LEVELS, LEVELS>;

impl FitTable {
    /// The lines and the width of `table`, each column's lines carried on
    /// beyond its last two by their spacing, as a start for a fit.
    fn from(table: &Table) -> FitTable {
        let extended = |lines: &[f64], width: f64| {
            let mut out = [0.0; LEVELS];
            for (k, line) in out.iter_mut().enumerate() {
                let last = lines.len() - 1;
                *line = if k <= last { lines[k] } else { lines[last] + (k - last) as f64 * (lines[last] - lines[last - 1]) };
            }
            (out, width)
        };
        Table {
            suit: table.suit.map(|side| side.map(|(lines, width)| extended(&lines, width))),
            notrump: table.notrump.map(|(lines, width)| extended(&lines, width)),
        }
    }

    /// The lines and the width of each column, in the order of [`COLUMNS`].
    fn columns_mut(&mut self) -> impl Iterator<Item = (&mut [f64], &mut f64)> {
        let suits = self.suit.iter_mut().flatten().map(|(lines, width)| (&mut lines[..], width));
        suits.chain(self.notrump.iter_mut().map(|(lines, width)| (&mut lines[..], width)))
    }
}

/// Questions that are alike to a fit: the column of [`COLUMNS`], the level
/// (tricks less [`FEWEST_TRICKS`]), the count of what is not weighed (in
/// eighths of a point) and the amounts of the parts that are.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct Key {
    column: u8,
    level: u8,
    base: i16,
    amounts: [u8; PARTS],
}

impl Key {
    /// Whether our side declares, and its trumps (`None` at notrump).
    fn column(&self) -> (bool, Option<usize>) {
        COLUMNS[usize::from(self.column)]
    }

    /// The kind of question ([`kind`]).
    fn kind(&self) -> usize {
        let (ours, fit) = self.column();
        kind(fit.is_none(), ours)
    }
}

/// Questions alike, and how many of them made.
#[derive(Clone, Copy, Debug)]
struct Group {
    key: Key,
    made: f64,
    count: f64,
}

/// What gives the questions of a deal: it calls its second argument with
/// each question's key and whether it made.
type Questions<'a> = dyn Fn(&Record, &mut dyn FnMut(Key, bool)) + Sync + 'a;

/// The groups of the questions of every deal of `records`, as `questions`
/// gives them.
fn grouped(records: &[&Record], questions: &Questions<'_>) -> Vec<Group> {
    grouped_by(records, questions, |_| 1.0)
}

/// [`grouped`], each deal's questions counting `weight` times as much.
fn grouped_by(records: &[&Record], questions: &Questions<'_>, weight: impl Fn(&Record) -> f64 + Sync) -> Vec<Group> {
    let add = |sums: &mut HashMap<Key, (f64, f64)>, key: Key, made: f64, count: f64| {
        let sum = sums.entry(key).or_default();
        *sum = (sum.0 + made, sum.1 + count);
    };
    let sums = records
        .par_iter()
        .fold(HashMap::new, |mut sums, record| {
            let w = weight(record);
            questions(record, &mut |key, made| add(&mut sums, key, w * f64::from(u8::from(made)), w));
            sums
        })
        .reduce(HashMap::new, |mut a, b| {
            for (key, (made, count)) in b {
                add(&mut a, key, made, count);
            }
            a
        });
    sums.into_iter().map(|(key, (made, count))| Group { key, made, count }).collect()
}

/// The lines and widths of a fit, and its weights.
#[derive(Clone, Debug)]
struct Fitted {
    weights: [[f64; PARTS]; 4],
    table: FitTable,
    /// The log-likelihood, and the number of questions.
    log_likelihood: f64,
    questions: f64,
}

impl Fitted {
    /// A start from `table` and `weights`.
    fn new(table: &FitTable, weights: [[f64; PARTS]; 4]) -> Fitted {
        Fitted { weights, table: table.clone(), log_likelihood: f64::NAN, questions: 0.0 }
    }

    /// The log loss a question.
    fn loss(&self) -> f64 {
        -self.log_likelihood / self.questions
    }

    /// The count of a group, its line and its width.
    fn count(&self, key: &Key) -> (f64, f64, f64) {
        let weights = &self.weights[key.kind()];
        let count = f64::from(key.base) / 8.0 + key.amounts.iter().zip(weights).map(|(&a, w)| f64::from(a) * w).sum::<f64>();
        let (ours, fit) = key.column();
        let (lines, width) = self.table.column(ours, fit);
        (count, lines[usize::from(key.level)], width)
    }

    /// The log-likelihood of `groups`.
    fn log_likelihood(&self, groups: &[Group]) -> f64 {
        groups
            .par_iter()
            .map(|g| {
                let (count, line, width) = self.count(&g.key);
                let (p, q) = tails((count - line) / width);
                g.made * p.ln() + (g.count - g.made) * q.ln()
            })
            .sum()
    }

    /// The parameters that a fit with the weights `free` moves: those
    /// weights, then each column's lines and width.
    fn parameters(&mut self, free: &[[bool; PARTS]; 4]) -> Vec<&mut f64> {
        let weights = self.weights.iter_mut().zip(free).flat_map(|(weights, free)| weights.iter_mut().zip(free).filter(|(_, &free)| free).map(|(w, _)| w));
        let columns = self.table.columns_mut().flat_map(|(lines, width)| lines.iter_mut().chain([width]));
        weights.chain(columns).collect()
    }
}

/// The two tails of the normal curve at `z`, each computed from its own
/// side (1 − Φ(z) rounds to 0 far out) and kept above 0.
fn tails(z: f64) -> (f64, f64) {
    let z = z.clamp(-35.0, 35.0);
    (normal(z).max(1e-300), normal(-z).max(1e-300))
}

/// Fits the lines and widths of `start`, and the weights where `free`, to
/// `groups` by maximum likelihood.
fn fit(groups: &[Group], start: Fitted, free: [[bool; PARTS]; 4]) -> Fitted {
    // Where each parameter is in the order of `Fitted::parameters`.
    let mut weight_index = [[None; PARTS]; 4];
    let mut next = 0;
    for (k, p) in (0..4).flat_map(|k| (0..PARTS).map(move |p| (k, p))).filter(|&(k, p)| free[k][p]) {
        weight_index[k][p] = Some(next);
        next += 1;
    }
    let mut first_line = [0; COLUMNS.len()];
    for (c, &(ours, fit)) in COLUMNS.iter().enumerate() {
        first_line[c] = next;
        next += start.table.column(ours, fit).0.len() + 1;
    }
    let size = next;
    let mut fitted = start;
    fitted.questions = groups.iter().map(|g| g.count).sum();
    fitted.log_likelihood = fitted.log_likelihood(groups);
    for _ in 0..200 {
        // The gradient and the expected curvature (Fisher information).
        let (gradient, fisher) = groups
            .par_iter()
            .fold(
                || (vec![0.0; size], vec![0.0; size * size]),
                |(mut gradient, mut fisher), g| {
                    let key = &g.key;
                    let (count, line, w) = fitted.count(key);
                    let z = (count - line) / w;
                    let (p, q) = tails(z);
                    let d = density(z.clamp(-35.0, 35.0));
                    let dz = g.made * d / p - (g.count - g.made) * d / q;
                    let information = g.count * d * d / (p * q);
                    // The slopes of z by the parameters it has: the weights
                    // of the parts it counts, its line and its width.
                    let mut slopes = [(0, 0.0); PARTS + 2];
                    let mut n = 0;
                    for (index, &a) in weight_index[key.kind()].iter().zip(&key.amounts) {
                        if let Some(i) = index.filter(|_| a > 0) {
                            slopes[n] = (i, f64::from(a) / w);
                            n += 1;
                        }
                    }
                    let first = first_line[usize::from(key.column)];
                    let (ours, fit) = key.column();
                    slopes[n] = (first + usize::from(key.level), -1.0 / w);
                    slopes[n + 1] = (first + fitted.table.column(ours, fit).0.len(), -z / w);
                    let slopes = &slopes[..n + 2];
                    for &(i, si) in slopes {
                        gradient[i] += dz * si;
                        for &(j, sj) in slopes {
                            fisher[i * size + j] += information * si * sj;
                        }
                    }
                    (gradient, fisher)
                },
            )
            .reduce(
                || (vec![0.0; size], vec![0.0; size * size]),
                |(mut ga, mut fa), (gb, fb)| {
                    ga.iter_mut().zip(&gb).for_each(|(a, b)| *a += b);
                    fa.iter_mut().zip(&fb).for_each(|(a, b)| *a += b);
                    (ga, fa)
                },
            );
        let step = solve(fisher, gradient, size);
        let theta: Vec<f64> = fitted.clone().parameters(&free).into_iter().map(|p| *p).collect();
        let mut scale = 1.0;
        let improved = loop {
            let mut next = fitted.clone();
            for ((p, t), s) in next.parameters(&free).into_iter().zip(&theta).zip(&step) {
                *p = t + scale * s;
            }
            if next.table.columns_mut().all(|(_, width)| *width > 0.0) {
                next.log_likelihood = next.log_likelihood(groups);
                if next.log_likelihood >= fitted.log_likelihood {
                    break Some(next);
                }
            }
            scale /= 2.0;
            if scale < 1e-6 {
                break None;
            }
        };
        let Some(next) = improved else { break };
        let gain = next.log_likelihood - fitted.log_likelihood;
        fitted = next;
        if gain < 1e-9 * fitted.questions {
            break;
        }
    }
    fitted
}

/// The solution `x` of `a x = b` for the `n` by `n` symmetric `a`, by
/// Gaussian elimination with partial pivoting.  `a` is positive but for the
/// parameters that no question has, whose rows are 0 and whose steps are 0.
pub(super) fn solve(mut a: Vec<f64>, mut b: Vec<f64>, n: usize) -> Vec<f64> {
    for i in 0..n {
        if a[i * n + i] == 0.0 {
            a[i * n + i] = 1.0;
        }
    }
    for col in 0..n {
        let pivot = (col..n).max_by(|&x, &y| a[x * n + col].abs().total_cmp(&a[y * n + col].abs())).unwrap();
        if pivot != col {
            for k in 0..n {
                a.swap(col * n + k, pivot * n + k);
            }
            b.swap(col, pivot);
        }
        let diagonal = a[col * n + col];
        for row in col + 1..n {
            let factor = a[row * n + col] / diagonal;
            if factor != 0.0 {
                for k in col..n {
                    a[row * n + k] -= factor * a[col * n + k];
                }
                b[row] -= factor * b[col];
            }
        }
    }
    let mut x = vec![0.0; n];
    for row in (0..n).rev() {
        let rest: f64 = (row + 1..n).map(|k| a[row * n + k] * x[k]).sum();
        x[row] = (b[row] - rest) / a[row * n + row];
    }
    x
}

/// The questions of the whole count of `record`: from each seat, partner's
/// hand known exactly, our side declaring each strain from the seat's hand
/// and theirs from the hand on its left, at each level of its column.
///
/// Only the levels that the formula has lines for, to its games, as for
/// [`WHOLE`].  A column's width is shared by all its levels, so the lines
/// that it is fitted with are not the same as when more levels are fitted.
fn whole_questions(record: &Record, question: &mut dyn FnMut(Key, bool)) {
    whole_questions_to(record, question, |ours, fit| WHOLE.column(ours, fit).0.len());
}

/// [`whole_questions`] to 13 tricks, for the lines of slams.
fn slam_questions(record: &Record, question: &mut dyn FnMut(Key, bool)) {
    // A slam of ours that the quick losers forbid is given no chance, so its
    // lines are fitted to the rest.
    for me in SEATS {
        let (mine, partner) = (record.hands[me].values(), record.hands[me + 2].values());
        let spare = STRAINS.map(|strain| 13 - super::losers::quick_losers(&mine, &partner, strain));
        whole_questions_for(record, me, question, |_, _| LEVELS, |ours, s, level| !ours || level + FEWEST_TRICKS <= spare[s]);
    }
}

/// [`whole_questions`] at each column's levels up to `levels`.
fn whole_questions_to(record: &Record, question: &mut dyn FnMut(Key, bool), levels: impl Fn(bool, Option<usize>) -> usize) {
    for me in SEATS {
        whole_questions_for(record, me, question, &levels, |_, _, _| true);
    }
}

/// [`whole_questions_to`] from the seat `me`, asking only the questions that
/// `asked(ours, strain's index, level)` allows.
fn whole_questions_for(
    record: &Record,
    me: Seat,
    question: &mut dyn FnMut(Key, bool),
    levels: impl Fn(bool, Option<usize>) -> usize,
    asked: impl Fn(bool, usize, usize) -> bool,
) {
    {
        let knowledge = Knowledge::exact(record.hands[me], record.hands[me + 2]);
        let (mine, partner) = (knowledge.hand.values(), knowledge.partner.0);
        for (ours, declarer) in [(true, Declarer::Me), (false, Declarer::Left)] {
            let base = (8.0 * points(&mine, &partner, ours)) as i16;
            for (s, strain) in STRAINS.into_iter().enumerate() {
                let fit = knowledge.trumps(strain, declarer);
                let amounts = amounts(&mine, &partner, &HandValuation::MAX, strain, ours);
                let Some(taken) = record.solved(declarer.seat(me)).map(|tricks| usize::from(tricks[s])) else { continue };
                for level in (0..levels(ours, fit)).filter(|&level| asked(ours, s, level)) {
                    question(Key { column: column(ours, fit) as u8, level: level as u8, base, amounts }, taken >= level + FEWEST_TRICKS);
                }
            }
        }
    }
}

/// The most that a line and a width of `fitted` differ from those of
/// `table`.
fn most_different<const S: usize, const N: usize>(fitted: &Fitted, table: &Table<S, N>) -> (f64, f64) {
    let (mut line, mut width) = (0.0f64, 0.0f64);
    for (ours, fit) in COLUMNS {
        let ((lines, fitted_width), (now, now_width)) = (fitted.table.column(ours, fit), table.column(ours, fit));
        for (a, b) in lines.iter().zip(now) {
            line = line.max((a - b).abs());
        }
        width = width.max((fitted_width - now_width).abs());
    }
    (line, width)
}

/// Prints the lines and widths of `fitted` as Rust, each column's up to its
/// `levels`, with the largest difference from those of `table`.
fn print_lines<const S: usize, const N: usize>(name: &str, fitted: &Fitted, table: &Table<S, N>, levels: impl Fn(bool, Option<usize>) -> usize) {
    println!("{name}: log loss {:.5} a question, over {} questions", fitted.loss(), fitted.questions);
    for (ours, fit) in COLUMNS {
        let (lines, width) = fitted.table.column(ours, fit);
        let side = if ours { "we declare" } else { "they declare" };
        match fit {
            Some(6) => println!("    {side} a suit, by trumps 6 or fewer to 10 or more: (lines from 4 tricks, width)"),
            None => println!("    {side} notrump: (lines from 4 tricks, width)"),
            _ => {}
        }
        let written: Vec<String> = lines[..levels(ours, fit)].iter().map(|l| format!("{l:.1}")).collect();
        println!("        ([{}], {width:.2}),", written.join(", "));
    }
    let most = most_different(fitted, table);
    println!("    most a line differs from the formula's: {:.2} points; a width: {:.3}", most.0, most.1);
}

/// The width of one normal curve for every contract that gives the most
/// likely chances of `groups` from the sheet's thresholds, the lines of
/// `fitted` to the whole point.
fn sheet_width(fitted: &Fitted, groups: &[Group]) -> f64 {
    let likelihood = |width: f64| -> f64 {
        groups
            .par_iter()
            .map(|g| {
                let (count, line, _) = fitted.count(&g.key);
                let (p, q) = tails((count - line.round()) / width);
                g.made * p.ln() + (g.count - g.made) * q.ln()
            })
            .sum()
    };
    golden_max(likelihood, 1.0, 6.0)
}

/// Where `f`, with one peak between `lo` and `hi`, is greatest, to within a
/// thousandth, by golden-section search.
fn golden_max(f: impl Fn(f64) -> f64, mut lo: f64, mut hi: f64) -> f64 {
    let r = (5f64.sqrt() - 1.0) / 2.0;
    let (mut a, mut b) = (hi - r * (hi - lo), lo + r * (hi - lo));
    let (mut fa, mut fb) = (f(a), f(b));
    while hi - lo > 1e-3 {
        if fa < fb {
            (lo, a, fa) = (a, b, fb);
            b = lo + r * (hi - lo);
            fb = f(b);
        } else {
            (hi, b, fb) = (b, a, fa);
            a = hi - r * (hi - lo);
            fa = f(a);
        }
    }
    (lo + hi) / 2.0
}

/// The points by which real play moves the lines of `fitted` at notrump or
/// at a suit: for each question of `groups` there, the chance of making when
/// the declarer loses a trick with the chance `loss` is that of the level
/// one up with that chance and its own otherwise, and the shift is fitted to
/// those chances by maximum likelihood.  The top level of each column has
/// no level above it and is left out.
fn real_play_shift(fitted: &Fitted, groups: &[Group], notrump: bool, loss: f64) -> f64 {
    // Each group's questions, its chance of making in real play, its count
    // above the line and its width.
    let questions: Vec<(f64, f64, f64, f64)> = groups
        .iter()
        .filter(|g| g.key.column().1.is_none() == notrump)
        .filter_map(|g| {
            let (ours, fit) = g.key.column();
            let (lines, _) = fitted.table.column(ours, fit);
            let above = *lines.get(usize::from(g.key.level) + 1)?;
            let (count, line, width) = fitted.count(&g.key);
            let real = (1.0 - loss) * normal((count - line) / width) + loss * normal((count - above) / width);
            Some((g.count, real, count - line, width))
        })
        .collect();
    let likelihood = |shift: f64| -> f64 {
        questions
            .par_iter()
            .map(|&(n, real, above, width)| {
                let (p, q) = tails((above - shift) / width);
                n * (real * p.ln() + (1.0 - real) * q.ln())
            })
            .sum()
    };
    golden_max(likelihood, 0.0, 3.0)
}

/// Fits the points formula to the training deals (seed 2 to 4 mod 5) of the
/// data ([`records`]: `TRICKS_DATA`, or the published data), and prints:
/// high-card points alone; the lines and widths of the whole count with the
/// [`WEIGHTS`] it uses, beside [`WHOLE`]; the weights left free, and what
/// each part is worth, the log loss lost by leaving it out; the points that
/// real play costs; the width of the sheet's one row of chances; and how far
/// the count that a player makes who does not know partner's trumps
/// ([`UNSHOWN`]) is from the whole count's lines, for each number of points
/// that it might add for them.  The lines for slams that it prints are those
/// to copy into [`SLAM`] only when `TRICKS_DATA` names deals solved from
/// before the opening lead; the published data are solved after the robot's.
#[test]
#[ignore = "prints the fit"]
fn fit_points_formula() {
    let started = std::time::Instant::now();
    let records = records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    let groups = grouped(&training, &whole_questions);
    println!("{} training deals, {} groups of questions, in {:.0} s", training.len(), groups.len(), started.elapsed().as_secs_f64());
    let hcp = fit(&groups, Fitted::new(&FitTable::from(&HCP), [[0.0; PARTS]; 4]), FIXED);
    print_lines("high-card points alone", &hcp, &HCP, |ours, fit| HCP.column(ours, fit).0.len());
    let whole = fit(&groups, Fitted::new(&FitTable::from(&WHOLE), WEIGHTS), FIXED);
    let levels = |ours, fit| WHOLE.column(ours, fit).0.len();
    print_lines("the whole count, by the formula's weights", &whole, &WHOLE, levels);
    let mut free = WEIGHTS.map(|kind| kind.map(|w| w != 0.0));
    // Nothing is shown to the fit, so partner's short suits never count in it
    // (`score_slam_signals` scores them).
    free[0][Part::PartnerShort as usize] = false;
    let freed = fit(&groups, whole.clone(), free);
    println!("the weights left free: log loss {:.5} a question ({:+.5} against the formula's weights)", freed.loss(), freed.loss() - whole.loss());
    for (k, name) in KINDS.iter().enumerate() {
        println!("{name}: each part's weight left free (the formula's), and the log loss a question that leaving it out adds");
        for part in Part::ALL {
            let p = part as usize;
            if !free[k][p] {
                continue;
            }
            let mut without = freed.clone();
            without.weights[k][p] = 0.0;
            let mut fewer = free;
            fewer[k][p] = false;
            let without = fit(&groups, without, fewer);
            println!("{:>22}: {:>7.3} ({:>4}) {:+.5}", format!("{part:?}"), freed.weights[k][p], in_eighths(WEIGHTS[k][p]), without.loss() - freed.loss());
        }
    }
    let slams = slam_lines(&training);
    print_lines("the count for slams, to 13 tricks", &slams, &SLAM, |_, _| LEVELS);
    let suit = real_play_shift(&whole, &groups, false, SUIT_EXPERT_LOSS);
    let notrump = real_play_shift(&whole, &groups, true, NOTRUMP_EXPERT_LOSS);
    println!("real play costs {suit:.2} points at a suit (REAL_PLAY_SUIT is {REAL_PLAY_SUIT}) and {notrump:.2} at notrump (REAL_PLAY_NOTRUMP is {REAL_PLAY_NOTRUMP})");
    println!("the sheet's one width fits best at {:.2} (SHEET_WIDTH is {SHEET_WIDTH})", sheet_width(&whole, &groups));
    // The same questions, counted as a player does who knows no more of
    // partner: on the whole count's thresholds, and on lines of its own.
    let ours_at_a_suit = |more: i16| {
        move |record: &Record, question: &mut dyn FnMut(Key, bool)| {
            whole_questions(record, &mut |key, made| {
                if key.column().0 && key.column().1.is_some() {
                    question(Key { base: key.base + 8 * more, ..key }, made);
                }
            });
        }
    };
    let loss = |fitted: &Fitted, groups: &[Group]| -fitted.log_likelihood(groups) / groups.iter().map(|g| g.count).sum::<f64>();
    println!("at a suit of ours, the whole count loses {:.5} a question", loss(&whole, &grouped(&training, &ours_at_a_suit(0))));
    let on_whole_lines = Fitted { weights: UNSHOWN, ..whole.clone() };
    for more in 0..=4 {
        let questions = grouped(&training, &ours_at_a_suit(more));
        let own_lines = fit(&questions, on_whole_lines.clone(), FIXED);
        println!("not knowing partner's trumps, {more} more (UNSHOWN_TRUMPS is {UNSHOWN_TRUMPS}): {:.5} on the whole count's lines, {:.5} on its own", loss(&on_whole_lines, &questions), loss(&own_lines, &questions));
    }
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}

/// The lines and widths of the whole count ([`WHOLE`]) are those fitted to
/// the training deals of the published data ([`published_records`],
/// downloaded the first time), to the tenth of a point and the hundredth that
/// they are written in.  So a change to the formula's count fails here until
/// its table is fitted again, by [`fit_points_formula`].
#[test]
fn the_formula_is_the_fit_of_the_published_data() {
    let records = published_records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    let whole = fit(&grouped(&training, &whole_questions), Fitted::new(&FitTable::from(&WHOLE), WEIGHTS), FIXED);
    let (line, width) = most_different(&whole, &WHOLE);
    assert!(line <= 0.05 && width <= 0.005, "the whole count's table is not its fit: a line differs by {line:.3}, a width by {width:.4}");
}

/// The lines and widths of the count for slams ([`SLAM`]) are those fitted
/// to the training deals of the published data solved from before the opening
/// lead ([`best_lead_records`]), as
/// [`the_formula_is_the_fit_of_the_published_data`] checks the count up to
/// game.
#[test]
fn the_slam_lines_are_the_fit_of_the_published_best_lead_data() {
    let records = best_lead_records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    let (line, width) = most_different(&slam_lines(&training), &SLAM);
    assert!(line <= 0.05 && width <= 0.005, "the slam count's table is not its fit: a line differs by {line:.3}, a width by {width:.4}");
}

/// Prints the slam lines fitted to the training deals of the published best
/// lead data, as Rust to paste into [`SLAM`], when
/// [`the_slam_lines_are_the_fit_of_the_published_best_lead_data`] fails.
#[test]
#[ignore = "prints the fit"]
fn fit_slam_lines() {
    let records = best_lead_records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    print_lines("the slam lines", &slam_lines(&training), &SLAM, |_, _| LEVELS);
}

/// How the whole count's lines to 13 tricks do on deals that they were not
/// fitted to.  The lines are fitted to the unbiased deals: `UNBIASED_DATA`
/// (files separated by commas, one `*` allowed in a file's name), or the
/// published data.  They are scored on the deals of slam data in
/// `SLAM_DATA`, which slam data chose by their hands alone, so the tricks they
/// take are as unbiased as any deal's, but their hands are not those of all
/// deals.  It prints, for each number of tricks, the log loss a question of
/// the lines from the unbiased deals, of lines fitted to the slam deals
/// themselves (the least that any lines could lose there), and the same
/// weighing each slam deal by one over its chance of being chosen, which
/// stands for all deals with a side in slam range; then where the lines are
/// by each fit, and how well calibrated the slam levels are.
#[test]
#[ignore = "prints the fit"]
fn fit_slam_levels() {
    let started = std::time::Instant::now();
    let (unbiased, held) = (unbiased_records(), slam_records());
    let (unbiased, held): (Vec<&Record>, Vec<&Record>) = (unbiased.iter().collect(), held.iter().collect());
    println!("{} unbiased deals, {} slam deals (weights up to {:.1})", unbiased.len(), held.len(), held.iter().map(|r| r.weight()).fold(0.0, f64::max));
    let from_unbiased = slam_lines(&unbiased);
    print_lines("fitted to the unbiased deals", &from_unbiased, &WHOLE, |_, _| LEVELS);

    let plain = grouped(&held, &slam_questions);
    let weighed = grouped_by(&held, &slam_questions, Record::weight);
    let on_plain = fit(&plain, from_unbiased.clone(), FIXED);
    let on_weighed = fit(&weighed, from_unbiased.clone(), FIXED);
    let level_loss = |fitted: &Fitted, groups: &[Group], level: usize| {
        let at: Vec<Group> = groups.iter().filter(|g| usize::from(g.key.level) == level).copied().collect();
        let questions: f64 = at.iter().map(|g| g.count).sum();
        (-fitted.log_likelihood(&at) / questions.max(1.0), questions)
    };
    println!("log loss a question on the slam deals, by tricks; unweighted, then weighed by one over the chance");
    println!("{:>7} {:>10} {:>9} {:>9} {:>9} | {:>9} {:>9} {:>9}", "tricks", "questions", "unbiased", "own fit", "gap", "unbiased", "own fit", "gap");
    for level in 0..LEVELS {
        let (a, n) = level_loss(&from_unbiased, &plain, level);
        let (b, _) = level_loss(&on_plain, &plain, level);
        let (c, _) = level_loss(&from_unbiased, &weighed, level);
        let (d, _) = level_loss(&on_weighed, &weighed, level);
        println!("{:>7} {n:>10.0} {a:>9.4} {b:>9.4} {:>+9.4} | {c:>9.4} {d:>9.4} {:>+9.4}", level + FEWEST_TRICKS, a - b, c - d);
    }
    println!("lines by the three fits (unbiased deals / slam deals / slam deals weighed), tricks 8 to 13");
    for (ours, fit) in [(true, None), (true, Some(8)), (true, Some(9)), (false, None), (false, Some(8))] {
        let name = format!("{} {}", if ours { "we declare" } else { "they declare" }, fit.map_or("notrump".to_string(), |f| format!("a suit, {f} trumps")));
        println!("  {name}");
        for (label, fitted) in [("unbiased", &from_unbiased), ("slam", &on_plain), ("weighed", &on_weighed)] {
            let (lines, width) = fitted.table.column(ours, fit);
            let written: Vec<String> = lines[4..].iter().map(|l| format!("{l:6.1}")).collect();
            println!("    {label:>9}: {} (width {width:.2})", written.join(" "));
        }
    }
    println!("calibration at 12 and 13 tricks on the slam deals (unweighted): predicted chance, questions, made");
    let edges = [0.0, 0.02, 0.1, 0.25, 0.5, 0.75, 0.9, 0.98, 1.0001];
    for level in [8, 9] {
        let mut bins = [(0.0, 0.0, 0.0); 8];
        for g in plain.iter().filter(|g| usize::from(g.key.level) == level) {
            let (count, line, width) = from_unbiased.count(&g.key);
            let p = normal((count - line) / width);
            let bin = edges.windows(2).position(|e| p >= e[0] && p < e[1]).unwrap();
            bins[bin].0 += g.count * p;
            bins[bin].1 += g.count;
            bins[bin].2 += g.made;
        }
        println!("  {} tricks:", level + FEWEST_TRICKS);
        for (bin, (predicted, n, made)) in bins.iter().enumerate() {
            if *n > 0.0 {
                println!("    {:>4.0}%–{:>3.0}%: predicted {:>5.1}%, made {:>5.1}% of {n:.0}", 100.0 * edges[bin], 100.0 * edges[bin + 1].min(1.0), 100.0 * predicted / n, 100.0 * made / n);
            }
        }
    }
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}

/// How [`score_slam_signals`] judges the chances: the count of
/// [`SLAM_WEIGHTS`] alone, and with none for a slam that has more quick losers
/// than it can spare, counted as a player does, the fewest that what partner
/// has shown allows ([`fewest_quick_losers`]).  Both by lines fitted to every
/// contract.
const RULES: [&str; 2] = ["count alone", "shown losers"];

/// The deals that nothing chose: those that `UNBIASED_DATA` names, or the
/// published data.
fn unbiased_records() -> Vec<Record> {
    match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    }
}

/// The slam data that `SLAM_DATA` names.
fn slam_records() -> Vec<Record> {
    records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data, as in ../target/slam-data/slam-*.jsonl"))
}

/// The lines to 13 tricks of the count of [`SLAM_WEIGHTS`], fitted to the
/// `unbiased` deals.
fn slam_lines(unbiased: &[&Record]) -> Fitted {
    fit(&grouped(unbiased, &slam_questions), Fitted::new(&FitTable::from(&WHOLE), SLAM_WEIGHTS), FIXED)
}

/// What a slam signal of partner's would tell, in [`score_slam_signals`].
struct Signal {
    name: &'static str,
    /// The key cards, as a reply to Blackwood does.
    keycards: bool,
    /// The side suits controlled on the first round, as cue bids do.
    controls: bool,
    /// A void, or that there is none.
    voids: bool,
    /// Whether only the deals where partner could splinter are scored.
    splinter_deals: bool,
    /// The splinter.
    splinter: bool,
    /// The signal that this one's worth is measured from, on the same deals.
    base: Option<usize>,
}

const NOTHING: Signal = Signal { name: "nothing more", keycards: false, controls: false, voids: false, splinter_deals: false, splinter: false, base: None };

const SIGNALS: [Signal; 7] = [
    NOTHING,
    Signal { name: "Blackwood", keycards: true, base: Some(0), ..NOTHING },
    Signal { name: "cue bids", controls: true, base: Some(0), ..NOTHING },
    Signal { name: "Blackwood and cue bids", keycards: true, controls: true, base: Some(0), ..NOTHING },
    Signal { name: "splinter deals, nothing more", splinter_deals: true, ..NOTHING },
    Signal { name: "splinter deals, the splinter", splinter_deals: true, splinter: true, base: Some(4), ..NOTHING },
    Signal { name: "Blackwood with voids", keycards: true, voids: true, base: Some(0), ..NOTHING },
];

/// A deal of a slam test: the strong seat that decides, its hand and
/// partner's, the trump suit of its fit, the tricks taken there, game's level,
/// and what partner has shown with each of [`SIGNALS`].
struct SlamDeal {
    me: crate::Seat,
    mine: bridge_deck::HandValuation,
    real: bridge_deck::HandValuation,
    trumps: Suit,
    taken: usize,
    game: usize,
    shown: [Option<(bridge_deck::HandValuation, bridge_deck::HandValuation)>; SIGNALS.len()],
}

/// The [`SlamDeal`] of `record`, unless the pair has no eight-card fit.
fn slam_deal(record: &Record) -> Option<SlamDeal> {
    use bridge_deck::HandValuation;
    let strong: Vec<_> = SEATS.into_iter().filter(|&seat| record.solved(seat).is_some()).collect();
    let me = strong[record.seed as usize % strong.len()];
    let (mine, real) = (record.hands[me].values(), record.hands[me + 2].values());
    let (length, trumps) = Suit::ALL.into_iter().map(|s| (mine.length[s] + real.length[s], s)).max_by_key(|&(n, s)| (n, s as u8)).unwrap();
    if length < 8 {
        return None;
    }
    let taken = usize::from(record.tricks(me)[STRAINS.iter().position(|&s| s == Some(trumps)).unwrap()]);
    let game = game_tricks(Some(trumps)) - 6;
    let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
    (min.hcp, max.hcp) = (real.hcp.saturating_sub(2), real.hcp + 2);
    min.length[trumps] = real.length[trumps].min(4);
    let side = || Suit::ALL.into_iter().filter(|&s| s != trumps);
    let short = side().filter(|&s| real.length[s] <= 1 && real.hcp_in_suit[s] <= 1).min_by_key(|&s| real.length[s]);
    let shown = SIGNALS.map(|signal| {
        if signal.splinter_deals && short.is_none() {
            return None;
        }
        let (mut min, mut max) = (min, max);
        if signal.keycards {
            (min.keycards[trumps], max.keycards[trumps]) = (real.keycards[trumps], real.keycards[trumps]);
        }
        if signal.controls {
            for s in side() {
                (min.first_round_control[s], max.first_round_control[s]) = (real.first_round_control[s], real.first_round_control[s]);
            }
        }
        // The reply shows a void where partner has one, and otherwise denies
        // it.
        if signal.voids {
            for s in Suit::ALL {
                if real.length[s] == 0 {
                    max.length[s] = 0;
                } else {
                    min.length[s] = min.length[s].max(1);
                }
            }
        }
        if let (true, Some(short)) = (signal.splinter, short) {
            max.length[short] = 1;
            max.hcp_in_suit[short] = 1;
        }
        Some((min, max))
    });
    Some(SlamDeal { me, mine, real, trumps, taken, game, shown })
}

/// Whether slam signals and quick losers help decide on a suit slam, on the
/// held-out slam deals of `SLAM_DATA` (`SLAM_DEALS` of them, 6000).  A seat
/// of the strong side with an eight-card fit deals partner's hand 200 times,
/// knowing partner's high-card points within 2 and up to four of partner's
/// trumps, and then also what a signal would show, taken from partner's real
/// hand: the key cards (Blackwood); which side suits partner controls on the
/// first round (cue bids); or a side suit in which partner has at most one
/// card, and no honour above the jack (a splinter, on the deals where partner
/// has one).  The last signal is a reply to Blackwood that also shows a void
/// or denies one.  It bids a grand slam when the mean chance of 13 tricks is
/// 58% or more, else a small one when that of 12 is 50% or more, and scores
/// that against game, not vulnerable.  By each of the [`RULES`].
#[test]
#[ignore = "deals hands for thousands of slam deals"]
fn score_slam_signals() {
    use crate::ai::dealing::deal_three;
    use crate::ai::knowledge::{imps, score};
    use bridge_deck::{Card, Cards};
    use rand::SeedableRng;
    let unbiased = unbiased_records();
    let deals: usize = std::env::var("SLAM_DEALS").map_or(6000, |n| n.parse().unwrap());
    let held = slam_records();
    let lines = slam_lines(&unbiased.iter().collect::<Vec<_>>());
    // For each deal and signal: by each rule over partner's dealt hands, then
    // by each with partner's real hand, the log loss of 12 and of 13 tricks
    // and the IMPs gained over game.
    type Results = [Option<[[f64; 3]; 2 * RULES.len()]>; SIGNALS.len()];
    let results: Vec<Results> = held
        .par_iter()
        .step_by((held.len() / deals).max(1))
        .filter_map(|record| {
            let SlamDeal { me, mine, real, trumps, taken, game, shown } = slam_deal(record)?;
            let any = (HandValuation::MIN, HandValuation::MAX);
            let mut cards: Vec<Card> = (Cards::ALL - record.hands[me]).into_iter().collect();
            let mut rng = rand::rngs::StdRng::seed_from_u64(record.seed);
            Some(shown.map(|shown| {
                let (min, max) = shown?;
                let partners = deal_three(&mut cards, [&(min, max), &any, &any], 200, 40_000, &mut rng);
                if partners.is_empty() {
                    return None;
                }
                // The count's chances of 12 and 13 tricks opposite `partner`,
                // knowing the short suits that `most` allows.
                let chances = |partner: &HandValuation, most: &HandValuation| -> [f64; 2] {
                    let count = slam_count(&mine, partner, most, Some(trumps), true);
                    let (lines, width) = lines.table.column(true, Some(usize::from(mine.length[trumps] + partner.length[trumps])));
                    [12, 13].map(|tricks| normal((count - lines[tricks - FEWEST_TRICKS]) / width))
                };
                Some(std::array::from_fn(|model| {
                    let (rule, seen) = (model % RULES.len(), model >= RULES.len());
                    let mut p = if seen {
                        chances(&real, &real)
                    } else {
                        let mut sum = [0.0; 2];
                        for partner in &partners {
                            let q = chances(partner, &max);
                            sum = [sum[0] + q[0], sum[1] + q[1]];
                        }
                        sum.map(|p| p / partners.len() as f64)
                    };
                    if rule == 1 {
                        let (min, max) = if seen { (&real, &real) } else { (&min, &max) };
                        let spare = 13 - fewest_quick_losers(&mine, min, max, Some(trumps)).expect("partner's hand is within what it shows");
                        for (i, tricks) in [12, 13].into_iter().enumerate() {
                            if tricks > spare {
                                p[i] = 0.0;
                            }
                        }
                    }
                    let loss = [12, 13].map(|tricks| {
                        let p = p[tricks - 12].clamp(1e-6, 1.0 - 1e-6);
                        -if taken >= tricks { p.ln() } else { (1.0 - p).ln() }
                    });
                    let level = if p[1] >= 0.58 { 7 } else if p[0] >= 0.5 { 6 } else { game };
                    [loss[0], loss[1], f64::from(imps(score(level, Some(trumps), false, taken) - score(game, Some(trumps), false, taken)))]
                }))
            }))
        })
        .collect();
    // The mean, and its standard error, of what `of` gives of each deal.
    let mean = |of: &dyn Fn(&Results) -> Option<f64>| {
        let values: Vec<f64> = results.iter().filter_map(of).collect();
        let (mean, error) = mean_and_error(&values);
        (mean, error, values.len())
    };
    println!("IMPs a deal over stopping in game (and the log loss of 12 and of 13 tricks), by each rule: {}", RULES.join(", "));
    for (signal, &Signal { name, base, .. }) in SIGNALS.iter().enumerate() {
        for (who, first) in [(name, 0), ("seeing partner's hand", RULES.len())] {
            let cells: Vec<String> = (first..first + RULES.len())
                .map(|m| {
                    let of = |k: usize| mean(&|r| r[signal].map(|s| s[m][k])).0;
                    format!("{:+.2} ({:.3} {:.3})", of(2), of(0), of(1))
                })
                .collect();
            println!("{who:>30} [{}]: {}", mean(&|r| r[signal].map(|_| 0.0)).2, cells.join("  "));
        }
        let change = |from: usize, to: usize| {
            let (mean, error, _) = mean(&|r| r[signal].map(|s| s[to][2] - s[from][2]));
            format!("{mean:+.3} ± {error:.3}")
        };
        println!("{:>30} {}", "quick losers add", change(0, 1));
        // What the signal is worth, on the same deals as nothing more.
        if let Some(base) = base {
            let (mean, error, _) = mean(&|r| Some(r[signal]?[1][2] - r[base]?[1][2]));
            println!("{:>30} {mean:+.3} ± {error:.3}", "worth of the signal");
        }
    }
}

/// Whether the count up to game ([`WEIGHTS`], AP) could be the count for
/// slams that people make (ASP, `robot/slam-model.md`): the log loss a
/// question of the whole count's questions, with its lines refitted, as each
/// of ASP's parts is added to it or put in place of AP's, beside what the
/// parts that AP has are worth.  AP already takes ASP's ½ off for each point
/// of the seat's honours outside trumps that are not protected, at a suit;
/// ASP also takes it off partner's, takes 1½ for each side suit that neither
/// hand controls (1 a suit with no ace at notrump), and counts the fit by a
/// point for each trump beyond eight in place of partner's trumps beyond
/// three, which within a column of the table (a fit) is no part at all, since
/// the lines are by fit.  The same ½ is tried where AP does not take it: at
/// notrump, and added to the opponents' count for our honours.
#[test]
#[ignore = "prints the fit"]
fn ap_as_asp() {
    let records = records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    let groups = grouped(&training, &whole_questions);
    let start = Fitted::new(&FitTable::from(&WHOLE), WEIGHTS);
    let base = fit(&groups, start.clone(), FIXED);
    println!("ROW AP as it is: log loss {:.5} a question", base.loss());
    let (short, trumps, unprotected, partner, uncontrolled) =
        (Part::Short as usize, Part::PartnerTrumps as usize, Part::Unprotected as usize, Part::PartnerUnprotected as usize, Part::Uncontrolled as usize);
    let with = |name: &str, change: &dyn Fn(&mut [[f64; PARTS]; 4])| {
        let mut weights = WEIGHTS;
        change(&mut weights);
        let fitted = fit(&groups, Fitted { weights, ..base.clone() }, FIXED);
        println!("ROW {name:60} {:+.5}", fitted.loss() - base.loss());
    };
    with("without the seat's short suits (what they are worth)", &|w| w[0][short] = 0.0);
    with("without the seat's unprotected honours (what they are worth)", &|w| w[0][unprotected] = 0.0);
    with("ASP's trumps: none of partner's beyond three", &|w| w[0][trumps] = 0.0);
    with("ASP's unprotected honours of partner's, -1/2 at a suit", &|w| w[0][partner] = -0.5);
    with("ASP's uncontrolled suits, -1 1/2 at a suit and -1 at notrump", &|w| (w[0][uncontrolled], w[1][uncontrolled]) = (-1.5, -1.0));
    with("the seat's unprotected honours, -1/2 at notrump too", &|w| w[1][unprotected] = -0.5);
    with("the seat's unprotected honours, +1/2 to the opponents' count", &|w| (w[2][unprotected], w[3][unprotected]) = (0.5, 0.5));
    let mut free = FIXED;
    for kind in &mut free {
        kind[unprotected] = true;
    }
    free[0][partner] = true;
    free[0][uncontrolled] = true;
    free[1][uncontrolled] = true;
    let freed = fit(&groups, base.clone(), free);
    let w = &freed.weights;
    println!(
        "ROW unprotected and uncontrolled left free: {:+.5}; the seat's unprotected {:+.3} at a suit, {:+.3} at notrump, {:+.3} and {:+.3} when they declare a suit and notrump; partner's {:+.3}; uncontrolled {:+.3} at a suit and {:+.3} at notrump",
        freed.loss() - base.loss(),
        w[0][unprotected],
        w[1][unprotected],
        w[2][unprotected],
        w[3][unprotected],
        w[0][partner],
        w[0][uncontrolled],
        w[1][uncontrolled]
    );
}


/// A question whose count is made elsewhere, for [`fit_counted`]: whether
/// our side declares, the declaring side's trumps (`None` at notrump), the
/// tricks, the count, the amounts of any parts whose weights are fitted, and
/// whether the declaring side took the tricks.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Counted {
    pub(crate) ours: bool,
    pub(crate) fit: Option<usize>,
    pub(crate) tricks: usize,
    pub(crate) count: f64,
    pub(crate) amounts: [u8; PARTS],
    pub(crate) made: bool,
}

/// The groups of `questions`, from [`FEWEST_TRICKS`] tricks up.
fn counted_groups(questions: &[Counted]) -> Vec<Group> {
    let mut sums: HashMap<Key, (f64, f64)> = HashMap::new();
    for q in questions.iter().filter(|q| q.tricks >= FEWEST_TRICKS && q.tricks < FEWEST_TRICKS + LEVELS) {
        let key = Key { column: column(q.ours, q.fit) as u8, level: (q.tricks - FEWEST_TRICKS) as u8, base: (8.0 * q.count).round() as i16, amounts: q.amounts };
        let sum = sums.entry(key).or_default();
        *sum = (sum.0 + f64::from(u8::from(q.made)), sum.1 + 1.0);
    }
    sums.into_iter().map(|(key, (made, count))| Group { key, made, count }).collect()
}

/// Fits lines and widths, and the weights where `free` from `start`, to
/// the `training` questions by maximum likelihood, from the lines of the
/// count for people ([`super::people::TOLD`]): from the whole count's, which
/// lie far from where its counts fall, the chances were all but certain and
/// gave the fit no curvature to step by; prints the lines, each column's to `levels`, and returns the log
/// loss a question of the training questions and of the `test` ones, and
/// the weights.
pub(crate) fn fit_counted(
    name: &str,
    training: &[Counted],
    test: &[Counted],
    start: [[f64; PARTS]; 4],
    free: [[bool; PARTS]; 4],
    levels: impl Fn(bool, Option<usize>) -> usize,
) -> (f64, f64, [[f64; PARTS]; 4]) {
    let groups = counted_groups(training);
    let fitted = fit(&groups, Fitted::new(&FitTable::from(&super::people::TOLD), start), free);
    print_lines(name, &fitted, &WHOLE, levels);
    let test_groups = counted_groups(test);
    let questions: f64 = test_groups.iter().map(|g| g.count).sum();
    (fitted.loss(), -fitted.log_likelihood(&test_groups) / questions, fitted.weights)
}

/// The chance by the whole count's own curve ([`WHOLE`], not the sheet's
/// rounded thresholds), double dummy: as [`chance_at`] gives it for
/// [`Counting::Whole`], but never quite 0 or 1, for a log loss.
pub(crate) fn whole_curve(ours: bool, fit: Option<usize>, tricks: usize, count: f64) -> Option<f64> {
    curve(&WHOLE, Play::DoubleDummy, ours, fit, tricks, count)
}
