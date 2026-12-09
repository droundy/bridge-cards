//! The points formula fitted to the double-dummy data by maximum likelihood:
//! the lines and widths of [`WHOLE`] and of the pair count's lines, the
//! [`WEIGHTS`] of the count's parts when they are left free, what each part
//! is worth to the fit, and the points that real play costs.  The ignored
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

use super::pair::{own_points, PAIR};
use super::*;
use crate::ai::datagen::{published_records, records, Record, SEATS, STRAINS};
use rayon::prelude::*;
use std::collections::HashMap;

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

impl Table {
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
    amounts: [u8; 5],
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
type Questions = dyn Fn(&Record, &mut dyn FnMut(Key, bool)) + Sync;

/// The groups of the questions of every deal of `records`, as `questions`
/// gives them.
fn grouped(records: &[&Record], questions: &Questions) -> Vec<Group> {
    let add = |sums: &mut HashMap<Key, (f64, f64)>, key: Key, made: f64, count: f64| {
        let sum = sums.entry(key).or_default();
        *sum = (sum.0 + made, sum.1 + count);
    };
    let sums = records
        .par_iter()
        .fold(HashMap::new, |mut sums, record| {
            questions(record, &mut |key, made| add(&mut sums, key, f64::from(u8::from(made)), 1.0));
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
    weights: [[f64; 5]; 4],
    table: Table,
    /// The log-likelihood, and the number of questions.
    log_likelihood: f64,
    questions: f64,
}

impl Fitted {
    /// A start from `table` and `weights`.
    fn new(table: &Table, weights: [[f64; 5]; 4]) -> Fitted {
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
    fn parameters(&mut self, free: &[[bool; 5]; 4]) -> Vec<&mut f64> {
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
fn fit(groups: &[Group], start: Fitted, free: [[bool; 5]; 4]) -> Fitted {
    // Where each parameter is in the order of `Fitted::parameters`.
    let mut weight_index = [[None; 5]; 4];
    let mut next = 0;
    for (k, p) in (0..4).flat_map(|k| (0..5).map(move |p| (k, p))).filter(|&(k, p)| free[k][p]) {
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
                    let mut slopes = [(0, 0.0); 7];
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
fn whole_questions(record: &Record, question: &mut dyn FnMut(Key, bool)) {
    for me in SEATS {
        let knowledge = Knowledge::exact(record.hands[me], record.hands[me + 2]);
        let (mine, partner) = (knowledge.hand.values(), knowledge.partner.0);
        for (ours, declarer) in [(true, Declarer::Me), (false, Declarer::Left)] {
            let base = (8.0 * points(&mine, &partner, ours)) as i16;
            for (s, strain) in STRAINS.into_iter().enumerate() {
                let fit = knowledge.trumps(strain, declarer);
                let amounts = amounts(&mine, &partner, strain, ours);
                let taken = usize::from(record.tricks[declarer.seat(me)][s]);
                for level in 0..WHOLE.column(ours, fit).0.len() {
                    question(Key { column: column(ours, fit) as u8, level: level as u8, base, amounts }, taken >= level + FEWEST_TRICKS);
                }
            }
        }
    }
}

/// The questions of the pair count of `record`: each side's two hands' own
/// parts ([`own_points`]) together, declaring each strain from the hand of
/// the two that takes more tricks.
fn pair_questions(record: &Record, question: &mut dyn FnMut(Key, bool)) {
    let hands = &record.hands;
    for a in [SEATS[0], SEATS[1]] {
        let b = a + 2;
        for (s, strain) in STRAINS.into_iter().enumerate() {
            let fit = strain.map(|trumps| hands[a].in_suit(trumps).len() + hands[b].in_suit(trumps).len());
            let base = (8.0 * (own_points(hands[a], strain) + own_points(hands[b], strain))).round() as i16;
            let taken = usize::from(record.tricks[a][s].max(record.tricks[b][s]));
            for level in 0..PAIR.column(true, fit).0.len() {
                question(Key { column: column(true, fit) as u8, level: level as u8, base, amounts: [0; 5] }, taken >= level + FEWEST_TRICKS);
            }
        }
    }
}

/// The columns of our side, or of both.
fn sides(both: bool) -> impl Iterator<Item = (bool, Option<usize>)> {
    COLUMNS.into_iter().filter(move |&(ours, _)| ours || both)
}

/// The most that a line and a width of `fitted`, our side's or both, differ
/// from those of `table`.
fn most_different(fitted: &Fitted, table: &Table, both_sides: bool) -> (f64, f64) {
    let (mut line, mut width) = (0.0f64, 0.0f64);
    for (ours, fit) in sides(both_sides) {
        let ((lines, fitted_width), (now, now_width)) = (fitted.table.column(ours, fit), table.column(ours, fit));
        for (a, b) in lines.iter().zip(now) {
            line = line.max((a - b).abs());
        }
        width = width.max((fitted_width - now_width).abs());
    }
    (line, width)
}

/// Prints the lines and widths of `fitted`, our side's or both, as Rust,
/// with the largest difference from those of `table`.
fn print_lines(name: &str, fitted: &Fitted, table: &Table, both_sides: bool) {
    println!("{name}: log loss {:.5} a question, over {} questions", fitted.loss(), fitted.questions);
    for (ours, fit) in sides(both_sides) {
        let (lines, width) = fitted.table.column(ours, fit);
        let side = if ours { "we declare" } else { "they declare" };
        match fit {
            Some(6) => println!("    {side} a suit, by trumps 6 or fewer to 10 or more: (lines 4 to 11 tricks, width)"),
            None => println!("    {side} notrump: (lines 4 to 9 tricks, width)"),
            _ => {}
        }
        let written: Vec<String> = lines.iter().map(|l| format!("{l:.1}")).collect();
        println!("        ([{}], {width:.2}),", written.join(", "));
    }
    let most = most_different(fitted, table, both_sides);
    println!("    most a line differs from the formula's: {:.2} points; a width: {:.3}", most.0, most.1);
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
/// real play costs; and the pair count's lines, beside [`PAIR`].
#[test]
#[ignore = "prints the fit"]
fn fit_points_formula() {
    let started = std::time::Instant::now();
    let records = records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    let groups = grouped(&training, &whole_questions);
    println!("{} training deals, {} groups of questions, in {:.0} s", training.len(), groups.len(), started.elapsed().as_secs_f64());
    let none = [[false; 5]; 4];
    let hcp = fit(&groups, Fitted::new(&HCP, [[0.0; 5]; 4]), none);
    print_lines("high-card points alone", &hcp, &HCP, true);
    let whole = fit(&groups, Fitted::new(&WHOLE, WEIGHTS), none);
    print_lines("the whole count, by the formula's weights", &whole, &WHOLE, true);
    let free = WEIGHTS.map(|kind| kind.map(|w| w != 0.0));
    let freed = fit(&groups, whole.clone(), free);
    println!("the weights left free: log loss {:.5} a question ({:+.5} against the formula's weights)", freed.loss(), freed.loss() - whole.loss());
    println!("{:>22} {}", "", Part::ALL.map(|p| format!("{:>14}", format!("{p:?}"))).join(""));
    for (k, name) in KINDS.iter().enumerate() {
        let cells = Part::ALL.map(|p| {
            let p = p as usize;
            if free[k][p] { format!("{:>7.3} ({:>4})", freed.weights[k][p], in_eighths(WEIGHTS[k][p])) } else { format!("{:>14}", "") }
        });
        println!("{name:>22} {}", cells.join(""));
    }
    println!("what each part is worth: the log loss a question that leaving it out of the free fit adds");
    for (k, name) in KINDS.iter().enumerate() {
        for p in Part::ALL {
            if !free[k][p as usize] {
                continue;
            }
            let mut without = freed.clone();
            without.weights[k][p as usize] = 0.0;
            let mut fewer = free;
            fewer[k][p as usize] = false;
            let without = fit(&groups, without, fewer);
            println!("{name:>22} {:>14}: {:+.5}", format!("{p:?}"), without.loss() - freed.loss());
        }
    }
    let suit = real_play_shift(&whole, &groups, false, SUIT_EXPERT_LOSS);
    let notrump = real_play_shift(&whole, &groups, true, NOTRUMP_EXPERT_LOSS);
    println!("real play costs {suit:.2} points at a suit (REAL_PLAY_SUIT is {REAL_PLAY_SUIT}) and {notrump:.2} at notrump (REAL_PLAY_NOTRUMP is {REAL_PLAY_NOTRUMP})");
    let pair = fit(&grouped(&training, &pair_questions), Fitted::new(&PAIR, WEIGHTS), none);
    print_lines("the pair count", &pair, &PAIR, false);
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}

/// The lines and widths of the whole count ([`WHOLE`]) and of the pair
/// count ([`PAIR`]) are those fitted to the training deals of the published
/// data ([`published_records`], downloaded the first time), to the tenth of
/// a point and the hundredth that they are written in.  So a change to the
/// formula's count fails here until its tables are fitted again, by
/// [`fit_points_formula`].
#[test]
fn the_formula_is_the_fit_of_the_published_data() {
    let records = published_records();
    let training: Vec<&Record> = records.iter().filter(|r| r.is_training()).collect();
    let none = [[false; 5]; 4];
    let whole = fit(&grouped(&training, &whole_questions), Fitted::new(&WHOLE, WEIGHTS), none);
    let pair = fit(&grouped(&training, &pair_questions), Fitted::new(&PAIR, WEIGHTS), none);
    for (name, (line, width)) in [("whole", most_different(&whole, &WHOLE, true)), ("pair", most_different(&pair, &PAIR, false))] {
        assert!(line <= 0.05 && width <= 0.005, "the {name} count's table is not its fit: a line differs by {line:.3}, a width by {width:.4}");
    }
}
