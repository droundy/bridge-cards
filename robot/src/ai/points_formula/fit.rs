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
use crate::ai::datagen::{published_records, records, records_in, Record, SEATS, STRAINS};
use rayon::prelude::*;
use std::collections::HashMap;

/// A fit with every weight left as it is.
const FIXED: [[bool; PARTS]; 4] = [[false; PARTS]; 4];

/// The weights of the count that the sheet gives a player who knows nothing
/// of partner's short suits and honours: the seat's own parts, with partner's
/// trumps beyond three standing for what it cannot see, at 1½ each, and
/// [`UNSHOWN_MORE`] points more.
const UNSHOWN: [[f64; PARTS]; 4] = [
    [0.5, 1.5, -0.5, 0.0, 0.25, 0.0, 0.0, 0.0, 0.0, 0.0],
    WEIGHTS[1],
    WEIGHTS[2],
    WEIGHTS[3],
];

/// The points that the count of [`UNSHOWN`] adds besides.
const UNSHOWN_MORE: i16 = 1;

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
#[derive(Clone, Debug)]
struct FitTable {
    suit: [[([f64; LEVELS], f64); 5]; 2],
    notrump: [([f64; LEVELS], f64); 2],
}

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
        let [ours, theirs] = [0, 1].map(|side| {
            ([0, 1, 2, 3, 4].map(|fit| {
                let (lines, width) = &table.suit[side][fit];
                extended(lines, *width)
            }), {
                let (lines, width) = &table.notrump[side];
                extended(lines, *width)
            })
        });
        FitTable { suit: [ours.0, theirs.0], notrump: [ours.1, theirs.1] }
    }

    /// The lines and the width of the column for `fit` trumps (`None` at
    /// notrump), our side declaring if `ours`.
    fn column(&self, ours: bool, fit: Option<usize>) -> (&[f64], f64) {
        let side = usize::from(!ours);
        match fit {
            Some(fit) => {
                let (lines, width) = &self.suit[side][fit.clamp(6, 10) - 6];
                (lines, *width)
            }
            None => {
                let (lines, width) = &self.notrump[side];
                (lines, *width)
            }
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
/// parameters that no question has (the pair count's for their side), whose
/// rows are 0 and whose steps are 0.
fn solve(mut a: Vec<f64>, mut b: Vec<f64>, n: usize) -> Vec<f64> {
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
    whole_questions_to(record, question, |_, _| LEVELS);
}

/// [`whole_questions`] at each column's levels up to `levels`.
fn whole_questions_to(record: &Record, question: &mut dyn FnMut(Key, bool), levels: impl Fn(bool, Option<usize>) -> usize) {
    for me in SEATS {
        let knowledge = Knowledge::exact(record.hands[me], record.hands[me + 2]);
        let (mine, partner) = (knowledge.hand.values(), knowledge.partner.0);
        for (ours, declarer) in [(true, Declarer::Me), (false, Declarer::Left)] {
            let base = (8.0 * points(&mine, &partner, ours)) as i16;
            for (s, strain) in STRAINS.into_iter().enumerate() {
                let fit = knowledge.trumps(strain, declarer);
                let amounts = amounts(&mine, &partner, strain, ours);
                let Some(taken) = record.solved(declarer.seat(me)).map(|tricks| usize::from(tricks[s])) else { continue };
                for level in 0..levels(ours, fit) {
                    question(Key { column: column(ours, fit) as u8, level: level as u8, base, amounts }, taken >= level + FEWEST_TRICKS);
                }
            }
        }
    }
}

/// The chance of `tricks` that the whole count gives by lines to 13 tricks
/// fitted to `records`: of a count, for our side or theirs and its trumps.
pub(super) fn slam_chances(records: &[&Record]) -> impl Fn(f64, bool, Option<usize>, usize) -> f64 + Sync {
    let start = Fitted::new(&FitTable::from(&WHOLE), WEIGHTS);
    let fitted = fit(&grouped(records, &slam_questions), start, FIXED);
    move |count, ours, trumps, tricks| {
        let (lines, width) = fitted.table.column(ours, trumps);
        normal((count - lines[tricks - FEWEST_TRICKS]) / width)
    }
}

/// The line and width of each question of [`slam_chances`].
pub(super) fn slam_lines(records: &[&Record]) -> impl Fn(bool, Option<usize>, usize) -> (f64, f64) + Sync {
    let start = Fitted::new(&FitTable::from(&WHOLE), WEIGHTS);
    let fitted = fit(&grouped(records, &slam_questions), start, FIXED);
    move |ours, trumps, tricks| {
        let (lines, width) = fitted.table.column(ours, trumps);
        (lines[tricks - FEWEST_TRICKS], width)
    }
}

/// The most that a line and a width of `fitted` differ from those of
/// `table`.
fn most_different(fitted: &Fitted, table: &Table) -> (f64, f64) {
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
fn print_lines(name: &str, fitted: &Fitted, table: &Table, levels: impl Fn(bool, Option<usize>) -> usize) {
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
/// the count that a player makes who knows nothing of partner's short suits
/// and honours ([`UNSHOWN`]) is from the whole count's lines.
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
    let free = WEIGHTS.map(|kind| kind.map(|w| w != 0.0));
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
    for more in [0, UNSHOWN_MORE] {
        let questions = grouped(&training, &ours_at_a_suit(more));
        let own_lines = fit(&questions, on_whole_lines.clone(), FIXED);
        println!("knowing nothing of partner's short suits and honours, {more} more: {:.5} on the whole count's lines, {:.5} on its own", loss(&on_whole_lines, &questions), loss(&own_lines, &questions));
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
    let unbiased = match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    };
    let held = records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data, as in target/slam-data/slam-*.jsonl"));
    let (unbiased, held): (Vec<&Record>, Vec<&Record>) = (unbiased.iter().collect(), held.iter().collect());
    println!("{} unbiased deals, {} slam deals (weights up to {:.1})", unbiased.len(), held.len(), held.iter().map(|r| r.weight()).fold(0.0, f64::max));
    let none = FIXED;
    let start = Fitted::new(&FitTable::from(&WHOLE), WEIGHTS);
    let from_unbiased = fit(&grouped(&unbiased, &slam_questions), start.clone(), none);
    print_lines("fitted to the unbiased deals", &from_unbiased, &WHOLE, |_, _| LEVELS);

    let plain = grouped(&held, &slam_questions);
    let weighed = grouped_by(&held, &slam_questions, Record::weight);
    let on_plain = fit(&plain, from_unbiased.clone(), none);
    let on_weighed = fit(&weighed, from_unbiased.clone(), none);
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

#[derive(Clone, Copy, Default)]
struct SlamScore {
    loss: [f64; 2],
    imps: f64,
    deals: f64,
}

/// How [`score_slam_signals`] judges the chances: the count alone, and the
/// count with none for a slam that has more quick losers than it can spare,
/// counted as a player does, the fewest that what partner has shown allows
/// ([`fewest_quick_losers`]).  Both by the lines fitted to every contract.
/// Then the same two with the count worked straight from partner's limits
/// ([`super::shown`]) in place of the one averaged over dealt hands.
const RULES: [&str; 4] = ["count alone", "shown losers", "from limits", "from limits and losers"];

/// What a slam signal of partner's would tell, in [`score_slam_signals`].
const SIGNALS: [&str; 7] = ["nothing more", "Blackwood", "cue bids", "Blackwood and cue bids", "splinter deals, nothing more", "splinter deals, the splinter", "Blackwood with voids"];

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
    let game = if matches!(trumps, Suit::Hearts | Suit::Spades) { 4 } else { 5 };
    let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
    (min.hcp, max.hcp) = (real.hcp.saturating_sub(2), real.hcp + 2);
    min.length[trumps] = real.length[trumps].min(4);
    let side = || Suit::ALL.into_iter().filter(|&s| s != trumps);
    let short = side().filter(|&s| real.length[s] <= 1 && real.hcp_in_suit[s] <= 1).min_by_key(|&s| real.length[s]);
    let shown = std::array::from_fn(|signal| {
        if (signal == 4 || signal == 5) && short.is_none() {
            return None;
        }
        let (mut min, mut max) = (min, max);
        if signal == 1 || signal == 3 || signal == 6 {
            (min.keycards[trumps], max.keycards[trumps]) = (real.keycards[trumps], real.keycards[trumps]);
        }
        if signal == 2 || signal == 3 {
            for s in side() {
                (min.first_round_control[s], max.first_round_control[s]) = (real.first_round_control[s], real.first_round_control[s]);
            }
        }
        // The reply shows a void where partner has one, and otherwise denies
        // it.
        if signal == 6 {
            for s in Suit::ALL {
                if real.length[s] == 0 {
                    max.length[s] = 0;
                } else {
                    min.length[s] = min.length[s].max(1);
                }
            }
        }
        if let (5, Some(short)) = (signal, short) {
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
/// has one).  It bids a grand
/// slam when the mean chance of 13 tricks is 58% or more, else a small one
/// when that of 12 is 50% or more, and scores that against game, not
/// vulnerable.  By each of the [`RULES`].  The last signal is a reply to
/// Blackwood that also shows a void or denies one.
#[test]
#[ignore = "deals hands for thousands of slam deals"]
fn score_slam_signals() {
    use crate::ai::dealing::deal_three;
    use crate::ai::knowledge::{imps, score};
    use bridge_deck::{Card, Cards, HandValuation};
    use rand::SeedableRng;
    let unbiased = match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    };
    let deals: usize = std::env::var("SLAM_DEALS").map_or(6000, |n| n.parse().unwrap());
    let held = records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data, as in target/slam-data/slam-*.jsonl"));
    let unbiased: Vec<&Record> = unbiased.iter().collect();
    let start = Fitted::new(&FitTable::from(&WHOLE), WEIGHTS);
    let alone = fit(&grouped(&unbiased, &slam_questions), start, FIXED);
    let from_limits = super::shown::Model {
        weights: WEIGHTS,
        line: |ours, fit, tricks: usize| {
            let (lines, width) = alone.table.column(ours, fit);
            (lines[tricks - FEWEST_TRICKS], width)
        },
        widen: true,
        player: None,
    };
    // For each signal: each rule over partner's dealt hands, then each with
    // partner's real hand.
    let sums = held
        .par_iter()
        .step_by((held.len() / deals).max(1))
        .map(|record| {
            let mut sums = [[SlamScore::default(); 2 * RULES.len()]; SIGNALS.len()];
            let Some(SlamDeal { me, mine, real, trumps, taken, game, shown }) = slam_deal(record) else { return sums };
            let any = (HandValuation::MIN, HandValuation::MAX);
            let mut cards: Vec<Card> = (Cards::ALL - record.hands[me]).into_iter().collect();
            let mut rng = rand::rngs::StdRng::seed_from_u64(record.seed);
            for (shown, sums) in shown.into_iter().zip(&mut sums) {
                let Some((min, max)) = shown else { continue };
                let partners = deal_three(&mut cards, [&(min, max), &any, &any], 200, 40_000, &mut rng);
                if partners.is_empty() {
                    continue;
                }
                // The count's chances of 12 and 13 tricks opposite `partner`.
                let chances = |partner: &HandValuation| -> [f64; 2] {
                    let count = whole_count(&mine, partner, Some(trumps), true);
                    let (lines, width) = alone.table.column(true, Some(usize::from(mine.length[trumps] + partner.length[trumps])));
                    [12, 13].map(|tricks| normal((count - lines[tricks - FEWEST_TRICKS]) / width))
                };
                let mut dealt = [0.0; 2];
                for partner in &partners {
                    let q = chances(partner);
                    dealt = [dealt[0] + q[0], dealt[1] + q[1]];
                }
                let dealt = dealt.map(|p| p / partners.len() as f64);
                for (model, sums) in sums.iter_mut().enumerate() {
                    let (rule, seen) = (model % RULES.len(), model >= RULES.len());
                    let partner = if seen { (real, real) } else { (min, max) };
                    let known = super::shown::Seen { mine, partner, left: any, right: any };
                    let mut p = match rule / 2 {
                        0 => if seen { chances(&real) } else { dealt },
                        _ => [12, 13].map(|tricks| super::shown::expected_chance(&known, Some(trumps), true, tricks, &from_limits)),
                    };
                    if rule % 2 == 1 {
                        let (min, max) = if seen { (&real, &real) } else { (&min, &max) };
                        let spare = 13 - fewest_quick_losers(&mine, min, max, Some(trumps)).expect("partner's hand is within what it shows");
                        for (i, tricks) in [12, 13].into_iter().enumerate() {
                            if tricks > spare {
                                p[i] = 0.0;
                            }
                        }
                    }
                    for (i, tricks) in [12, 13].into_iter().enumerate() {
                        let p = p[i].clamp(1e-6, 1.0 - 1e-6);
                        sums.loss[i] -= if taken >= tricks { p.ln() } else { (1.0 - p).ln() };
                    }
                    let level = if p[1] >= 0.58 { 7 } else if p[0] >= 0.5 { 6 } else { game };
                    sums.imps += f64::from(imps(score(level, Some(trumps), false, taken) - score(game, Some(trumps), false, taken)));
                    sums.deals += 1.0;
                }
            }
            sums
        })
        .reduce(
            || [[SlamScore::default(); 2 * RULES.len()]; SIGNALS.len()],
            |mut a, b| {
                for (a, b) in a.iter_mut().flatten().zip(b.iter().flatten()) {
                    a.loss = [a.loss[0] + b.loss[0], a.loss[1] + b.loss[1]];
                    a.imps += b.imps;
                    a.deals += b.deals;
                }
                a
            },
        );
    println!("IMPs a deal over stopping in game (and the log loss of 12 and of 13 tricks), by each rule: {}", RULES.join(", "));
    for (name, sums) in SIGNALS.iter().zip(sums) {
        for (who, sums) in [(*name, &sums[..RULES.len()]), ("seeing partner's hand", &sums[RULES.len()..])] {
            let cells: Vec<String> = sums.iter().map(|s| format!("{:+.2} ({:.3} {:.3})", s.imps / s.deals, s.loss[0] / s.deals, s.loss[1] / s.deals)).collect();
            println!("{who:>30} [{:.0}]: {}", sums[0].deals, cells.join("  "));
        }
    }
}

/// The rules of the count that a player might leave out, and the parts of
/// each.
const COUNT_RULES: [(&str, &[Part]); 7] = [
    ("short suits", &[Part::Short, Part::PartnerShort]),
    ("partner's long trumps", &[Part::PartnerTrumps]),
    ("unguarded honours", &[Part::Unprotected, Part::PartnerUnprotected]),
    ("trump honours", &[Part::TrumpHonours, Part::PartnerTrumpHonours]),
    ("honours opposite shortness", &[Part::Unneeded]),
    ("ace opposite a singleton", &[Part::AceBySingleton]),
    ("their trumps stacked", &[Part::Stack]),
];

/// A count that [`score_count_rules`] scores: what it leaves out, and how
/// its weights and its chances are found.
struct Variant {
    name: String,
    without: Vec<Part>,
    widen: bool,
    refit: bool,
    player: Option<f64>,
}

/// What each rule of the count is worth to a seat that counts from its own
/// hand and what has been shown ([`super::shown`]), with the lines fitted
/// again to what is counted.  On a moment of each of `SHOWN_TEST` (20,000)
/// test deals: the log loss of our contracts to game, and the IMPs of
/// deciding on game and on a small slam.  On the slam deals of `SLAM_DATA`:
/// the IMPs over game of deciding on slam with quick losers, by what partner
/// has shown.
#[test]
#[ignore = "fits for minutes"]
fn score_count_rules() {
    use super::shown::{expected_chance, moment, seen, Model, Seen};
    use crate::ai::knowledge::{imps, score};
    use bridge_deck::HandValuation;
    let unbiased = match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    };
    let unbiased: Vec<&Record> = unbiased.iter().collect();
    let held = records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data, as in target/slam-data/slam-*.jsonl"));
    let deals: usize = std::env::var("SLAM_DEALS").map_or(6000, |n| n.parse().unwrap());
    let slams: Vec<SlamDeal> = held.iter().step_by((held.len() / deals).max(1)).filter_map(slam_deal).collect();
    let to_score: usize = std::env::var("SHOWN_TEST").map_or(20_000, |v| v.parse().unwrap());
    let tests = records();
    let tests: Vec<&Record> = tests.iter().filter(|r| r.is_test()).take(to_score).collect();
    let groups = grouped(&unbiased, &slam_questions);

    // Every rule, all but each one, and then the few that matter, also with
    // their weights fitted again and as a player would count them.
    let only = |names: &[&str]| -> Vec<Part> { COUNT_RULES.iter().filter(|(n, _)| !names.contains(n)).flat_map(|(_, parts)| parts.iter().copied()).collect() };
    let variant = |name: String, without: Vec<Part>| Variant { name, without, widen: true, refit: false, player: None };
    let short: &[&str] = &["short suits"];
    let three: &[&str] = &["short suits", "honours opposite shortness", "unguarded honours", "their trumps stacked"];
    let mut variants = vec![variant("every rule".into(), vec![])];
    variants.extend(COUNT_RULES.iter().map(|(name, parts)| variant(format!("without {name}"), parts.to_vec())));
    variants.push(variant("points alone".into(), only(&[])));
    for refit in [false, true] {
        for (name, rules) in [("short suits", short), ("short, wasted", &three[..2]), ("short, wasted, unguarded", &three[..3]), ("short, wasted, unguarded, stack", three)] {
            let name = if refit { format!("{name}, refitted") } else { name.to_string() };
            variants.push(Variant { refit, ..variant(name, only(rules)) });
        }
    }
    variants.push(Variant { widen: false, ..variant("every rule, no widening".into(), vec![]) });
    for more in [0.0, 1.0, 2.0, 3.0, 4.0] {
        for (name, rules) in [("short", short), ("three rules", three)] {
            variants.push(Variant { widen: false, player: Some(more), ..variant(format!("a player: {name}, +{more}"), only(rules)) });
        }
    }

    println!("{:>40} {:>8} {:>8} {:>8} {:>8} {:>8} | {:>8} {:>8} {:>8} {:>8}", "", "loss su", "loss NT", "their su", "game", "slam", "nothing", "keys+v", "cues+k", "splint");
    println!("{:>40} (the last column is the log loss with both hands known)", "");
    for Variant { name, without, widen, refit, player } in variants {
        let mut weights = WEIGHTS;
        for part in without {
            weights.iter_mut().for_each(|w| w[part as usize] = 0.0);
        }
        // A refit moves the weights that are counted, one for both hands'
        // short suits and so on being left to the fit.
        let mut free = FIXED;
        if refit {
            free.iter_mut().zip(&weights).for_each(|(free, weights)| free.iter_mut().zip(weights).for_each(|(free, &w)| *free = w != 0.0));
        }
        let fitted = fit(&groups, Fitted::new(&FitTable::from(&WHOLE), weights), free);
        let weights = fitted.weights;
        if refit {
            println!("{:>40} {}", "its weights", Part::ALL.iter().filter(|&&p| weights[0][p as usize] != 0.0 || weights[2][p as usize] != 0.0).map(|&p| format!("{p:?} {:.2}/{:.2}", weights[0][p as usize], weights[2][p as usize])).collect::<Vec<_>>().join(", "));
        }
        let model = Model {
            weights,
            line: |ours, fit, tricks: usize| {
                let (lines, width) = fitted.table.column(ours, fit);
                (lines[tricks - FEWEST_TRICKS], width)
            },
            widen,
            player,
        };
        // The log loss and its questions at a suit and at notrump, and the
        // IMPs and decisions on game and on a small slam.
        let moments = tests
            .par_iter()
            .map(|record| {
                let (seat, knowledge) = moment(record);
                let known = seen(&knowledge);
                let mut sums = [(0.0, 0.0); 5];
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    if strain.is_some() {
                        let theirs = usize::from(record.tricks(seat + 1)[s]);
                        for tricks in super::shown::FIRST..=game_tricks(strain) {
                            let p = expected_chance(&known, strain, false, tricks, &model).clamp(1e-6, 1.0 - 1e-6);
                            sums[4] = (sums[4].0 - if theirs >= tricks { p.ln() } else { (1.0 - p).ln() }, sums[4].1 + 1.0);
                        }
                    }
                    let taken = usize::from(record.tricks(seat)[s]);
                    let game = game_tricks(strain);
                    let chance = |tricks| expected_chance(&known, strain, true, tricks, &model);
                    for tricks in super::shown::FIRST..=game {
                        let p = chance(tricks).clamp(1e-6, 1.0 - 1e-6);
                        let sum = &mut sums[usize::from(strain.is_none())];
                        *sum = (sum.0 - if taken >= tricks { p.ln() } else { (1.0 - p).ln() }, sum.1 + 1.0);
                    }
                    let level = game - 6;
                    for (i, (tricks, bid, rest, threshold)) in [(game, level, level - 1, 0.45), (12, 6, level, 0.5)].into_iter().enumerate() {
                        let gained = if chance(tricks) >= threshold { f64::from(imps(score(bid, strain, false, taken) - score(rest, strain, false, taken))) } else { 0.0 };
                        sums[2 + i] = (sums[2 + i].0 + gained, sums[2 + i].1 + 1.0);
                    }
                }
                sums
            })
            .reduce(|| [(0.0, 0.0); 5], |a, b| std::array::from_fn(|i| (a[i].0 + b[i].0, a[i].1 + b[i].1)));
        // Nothing more, Blackwood with voids, Blackwood and cue bids, and
        // the splinter.
        let slam = [0, 6, 3, 5].map(|signal| {
            let (gained, count) = slams
                .par_iter()
                .filter_map(|deal| {
                    let (min, max) = deal.shown[signal]?;
                    let any = (HandValuation::MIN, HandValuation::MAX);
                    let known = Seen { mine: deal.mine, partner: (min, max), left: any, right: any };
                    let strain = Some(deal.trumps);
                    let spare = 13 - fewest_quick_losers(&deal.mine, &min, &max, strain).expect("partner's hand is within what it shows");
                    let chance = |tricks| if tricks > spare { 0.0 } else { expected_chance(&known, strain, true, tricks, &model) };
                    let level = if chance(13) >= 0.58 { 7 } else if chance(12) >= 0.5 { 6 } else { deal.game };
                    Some((f64::from(imps(score(level, strain, false, deal.taken) - score(deal.game, strain, false, deal.taken))), 1.0))
                })
                .reduce(|| (0.0, 0.0), |a, b| (a.0 + b.0, a.1 + b.1));
            gained / count
        });
        println!(
            "{name:>40} {:>8.4} {:>8.4} {:>8.4} {:>8.1} {:>8.1} | {:>+8.2} {:>+8.2} {:>+8.2} {:>+8.2} | {:.5}",
            moments[0].0 / moments[0].1,
            moments[1].0 / moments[1].1,
            moments[4].0 / moments[4].1,
            1000.0 * moments[2].0 / moments[2].1,
            1000.0 * moments[3].0 / moments[3].1,
            slam[0],
            slam[1],
            slam[2],
            slam[3],
            fitted.loss(),
        );
    }
}
