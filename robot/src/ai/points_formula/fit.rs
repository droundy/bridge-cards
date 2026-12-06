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
//! with a line for each level and a width for each column (whose side
//! declares, and its trumps or notrump), and the weights of [`WEIGHTS`] by
//! the kind of question.  The high-card points are the unit, so they have no
//! weight of their own.  The log-likelihood is fitted by Fisher scoring: a
//! Newton step with the expected curvature, which for a probit is positive,
//! and a step halved until the likelihood rises.  With the weights fixed the
//! fit is a probit regression in each column, whose log-likelihood is
//! concave in the lines and the inverse width, so it has one best answer.

use super::pair::{own_points, PAIR_NOTRUMP, PAIR_SUIT};
use super::*;
use crate::ai::datagen::STRAINS;
use crate::Seat;
use bridge_deck::Cards;
use rayon::prelude::*;
use std::collections::HashMap;

/// The columns of a fit: our side's suits by its trumps (6 or fewer to 10
/// or more), theirs by theirs, then notrump for ours and for theirs.
const COLUMNS: usize = 12;

/// The column of a question: `fit` trumps for the declaring side (`None` at
/// notrump), declared by our side if `ours`.
fn column(fit: Option<usize>, ours: bool) -> usize {
    let side = usize::from(!ours);
    match fit {
        Some(fit) => 5 * side + fit.clamp(6, 10) - 6,
        None => 10 + side,
    }
}

/// The levels of a column: 7 to 11 tricks at a suit, 7 to 9 at notrump.
fn levels(column: usize) -> usize {
    if column >= 10 { 3 } else { 5 }
}

/// Questions that are alike to a fit: the column, the level (tricks less
/// 7), the kind ([`kind`]), the count of what is not weighed (in eighths of
/// a point) and the amounts of the parts that are.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct Key {
    column: u8,
    level: u8,
    kind: u8,
    base: i16,
    amounts: [u8; 5],
}

/// Questions alike, and how many of them made.
#[derive(Clone, Copy, Debug)]
struct Group {
    key: Key,
    made: f64,
    count: f64,
}

/// Adds `count` questions of `key`, `made` of which made, to `groups`.
fn add(groups: &mut HashMap<Key, (f64, f64)>, key: Key, made: bool) {
    let entry = groups.entry(key).or_default();
    entry.0 += f64::from(u8::from(made));
    entry.1 += 1.0;
}

/// The lines and widths of a fit, and its weights.
#[derive(Clone, Debug)]
struct Fitted {
    weights: [[f64; 5]; 4],
    lines: [[f64; 5]; COLUMNS],
    widths: [f64; COLUMNS],
    /// The log-likelihood, and the number of questions.
    log_likelihood: f64,
    questions: f64,
}

impl Fitted {
    /// A start from the lines and widths of `table`, and `weights`.
    fn from_table(table: &Table, weights: [[f64; 5]; 4]) -> Fitted {
        let mut lines = [[0.0; 5]; COLUMNS];
        let mut widths = [0.0; COLUMNS];
        for side in 0..2 {
            for f in 0..5 {
                (lines[5 * side + f], widths[5 * side + f]) = table.suit[side][f];
            }
            let (notrump, width) = table.notrump[side];
            lines[10 + side][..3].copy_from_slice(&notrump);
            widths[10 + side] = width;
        }
        Fitted { weights, lines, widths, log_likelihood: f64::NAN, questions: 0.0 }
    }

    /// The log loss a question.
    fn loss(&self) -> f64 {
        -self.log_likelihood / self.questions
    }

    /// The fit's z of a group, and its count.
    fn z(&self, key: &Key) -> (f64, f64) {
        let weights = &self.weights[usize::from(key.kind)];
        let count = f64::from(key.base) / 8.0 + key.amounts.iter().zip(weights).map(|(&a, w)| f64::from(a) * w).sum::<f64>();
        let c = usize::from(key.column);
        ((count - self.lines[c][usize::from(key.level)]) / self.widths[c], count)
    }

    /// The log-likelihood of `groups`.
    fn log_likelihood(&self, groups: &[Group]) -> f64 {
        groups
            .par_iter()
            .map(|g| {
                let (z, _) = self.z(&g.key);
                g.made * log_normal(z) + (g.count - g.made) * log_normal(-z)
            })
            .sum()
    }
}

/// The log of [`normal`], for any `x` that a fit meets.
fn log_normal(x: f64) -> f64 {
    normal(x.clamp(-35.0, 35.0)).max(1e-300).ln()
}

/// The standard normal density.
fn density(x: f64) -> f64 {
    (-x * x / 2.0).exp() / (2.0 * std::f64::consts::PI).sqrt()
}

/// Fits the lines and widths of `start`, and the weights where `free`, to
/// `groups` by maximum likelihood.
fn fit(groups: &[Group], start: Fitted, free: [[bool; 5]; 4]) -> Fitted {
    // The parameters: the free weights, then the lines, then the widths.
    let weights: Vec<(usize, usize)> = (0..4).flat_map(|k| (0..5).map(move |p| (k, p))).filter(|&(k, p)| free[k][p]).collect();
    let n_weights = weights.len();
    let line = |c: usize, level: usize| n_weights + 5 * c + level;
    let width = |c: usize| n_weights + 5 * COLUMNS + c;
    let size = n_weights + 6 * COLUMNS;
    let weight_index = |k: usize, p: usize| weights.iter().position(|&w| w == (k, p));
    let get = |fitted: &Fitted| {
        let mut theta = vec![0.0; size];
        for (i, &(k, p)) in weights.iter().enumerate() {
            theta[i] = fitted.weights[k][p];
        }
        for c in 0..COLUMNS {
            for level in 0..5 {
                theta[line(c, level)] = fitted.lines[c][level];
            }
            theta[width(c)] = fitted.widths[c];
        }
        theta
    };
    let set = |fitted: &mut Fitted, theta: &[f64]| {
        for (i, &(k, p)) in weights.iter().enumerate() {
            fitted.weights[k][p] = theta[i];
        }
        for c in 0..COLUMNS {
            for level in 0..5 {
                fitted.lines[c][level] = theta[line(c, level)];
            }
            fitted.widths[c] = theta[width(c)];
        }
    };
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
                    let (z, count) = fitted.z(key);
                    let c = usize::from(key.column);
                    let w = fitted.widths[c];
                    let z = z.clamp(-35.0, 35.0);
                    // Each tail from its own side, as 1 − Φ(z) rounds to 0 far out.
                    let (p, q, d) = (normal(z).max(1e-300), normal(-z).max(1e-300), density(z));
                    let dz = g.made * d / p - (g.count - g.made) * d / q;
                    let information = g.count * d * d / (p * q);
                    // The slopes of z by the parameters it has.
                    let mut slopes: Vec<(usize, f64)> = Vec::with_capacity(7);
                    for (p, &a) in key.amounts.iter().enumerate() {
                        if let Some(i) = weight_index(usize::from(key.kind), p).filter(|_| a > 0) {
                            slopes.push((i, f64::from(a) / w));
                        }
                    }
                    slopes.push((line(c, usize::from(key.level)), -1.0 / w));
                    slopes.push((width(c), -(count - fitted.lines[c][usize::from(key.level)]) / (w * w)));
                    for &(i, si) in &slopes {
                        gradient[i] += dz * si;
                        for &(j, sj) in &slopes {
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
        let theta = get(&fitted);
        let mut scale = 1.0;
        let improved = loop {
            let mut next = fitted.clone();
            set(&mut next, &theta.iter().zip(&step).map(|(t, s)| t + scale * s).collect::<Vec<_>>());
            if next.widths.iter().all(|&w| w > 0.0) {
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

/// The solution `x` of `a x = b` for the `n` by `n` symmetric `a`, which is
/// positive but for parameters that no question has, whose steps are 0.
fn solve(mut a: Vec<f64>, mut b: Vec<f64>, n: usize) -> Vec<f64> {
    for i in 0..n {
        if a[i * n + i] <= 0.0 {
            a[i * n + i] = 1.0;
        }
    }
    // Gaussian elimination with partial pivoting.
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

/// The training deals (seed 2 to 4 mod 5) of `TRICKS_DATA`, each as its
/// four hands (by [`Seat`] number) and the tricks of each declarer by
/// [`STRAINS`].
fn training_deals() -> Vec<([Cards; 4], [[u8; 5]; 4])> {
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .collect();
    lines
        .par_iter()
        .filter_map(|line| {
            let record: serde_json::Value = serde_json::from_str(line).unwrap();
            if record["seed"].as_u64().unwrap() % 5 < 2 {
                return None;
            }
            let seats = [Seat::South, Seat::West, Seat::North, Seat::East];
            let hands = seats.map(|seat| record["hands"][seat.name()].as_str().unwrap().parse::<Cards>().unwrap());
            let tricks = seats.map(|seat| std::array::from_fn(|s| record["tricks"][seat.name()][s].as_u64().unwrap() as u8));
            Some((hands, tricks))
        })
        .collect()
}

/// The questions of the whole count: from each seat, partner's hand known
/// exactly, our side declaring each strain from the seat's hand and theirs
/// from the hand on its left, at each level of its column.
fn whole_groups(deals: &[([Cards; 4], [[u8; 5]; 4])]) -> Vec<Group> {
    let groups = deals
        .par_iter()
        .fold(HashMap::new, |mut groups, (hands, tricks)| {
            for me in 0..4 {
                let (mine, partner) = (hands[me].values(), hands[(me + 2) % 4].values());
                for (ours, declarer) in [(true, me), (false, (me + 1) % 4)] {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let fit = strain.map(|trumps| {
                            let fit = usize::from(mine.length[trumps] + partner.length[trumps]);
                            if ours { fit } else { 13 - fit }
                        });
                        let (points, _) = whole_parts(&mine, &partner, strain, ours);
                        let c = column(fit, ours);
                        for level in 0..levels(c) {
                            let key = Key { column: c as u8, level: level as u8, kind: kind(strain, ours) as u8, base: (8.0 * points) as i16, amounts: amounts(&mine, &partner, strain, ours) };
                            add(&mut groups, key, usize::from(tricks[declarer][s]) >= level + 7);
                        }
                    }
                }
            }
            groups
        })
        .reduce(HashMap::new, merge);
    groups.into_iter().map(|(key, (made, count))| Group { key, made, count }).collect()
}

/// The questions of the pair count: each side's two hands' own parts
/// ([`own_points`]) together, declaring each strain from the hand of the two
/// that takes more tricks.
fn pair_groups(deals: &[([Cards; 4], [[u8; 5]; 4])]) -> Vec<Group> {
    let groups = deals
        .par_iter()
        .fold(HashMap::new, |mut groups, (hands, tricks)| {
            for (a, b) in [(0, 2), (1, 3)] {
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    let fit = strain.map(|trumps| hands[a].in_suit(trumps).len() + hands[b].in_suit(trumps).len());
                    let pair = own_points(hands[a], strain) + own_points(hands[b], strain);
                    let taken = usize::from(tricks[a][s].max(tricks[b][s]));
                    let c = column(fit, true);
                    for level in 0..levels(c) {
                        let key = Key { column: c as u8, level: level as u8, kind: kind(strain, true) as u8, base: (8.0 * pair).round() as i16, amounts: [0; 5] };
                        add(&mut groups, key, taken >= level + 7);
                    }
                }
            }
            groups
        })
        .reduce(HashMap::new, merge);
    groups.into_iter().map(|(key, (made, count))| Group { key, made, count }).collect()
}

/// The groups of `a` and `b` together.
fn merge(mut a: HashMap<Key, (f64, f64)>, b: HashMap<Key, (f64, f64)>) -> HashMap<Key, (f64, f64)> {
    for (key, (made, count)) in b {
        let entry = a.entry(key).or_default();
        entry.0 += made;
        entry.1 += count;
    }
    a
}

/// Prints the lines and widths of the `sides` of `fitted` as Rust, with the
/// largest difference from those of `table`.
fn print_lines(name: &str, fitted: &Fitted, table: &Table, sides: usize) {
    let now = Fitted::from_table(table, WEIGHTS);
    let mut most: (f64, f64) = (0.0, 0.0);
    println!("{name}: log loss {:.5} a question, over {} questions", fitted.loss(), fitted.questions);
    for side in 0..sides {
        println!("    {} a suit, by trumps 6 or fewer to 10 or more: (lines 7 to 11 tricks, width)", if side == 0 { "we declare" } else { "they declare" });
        for c in 5 * side..5 * side + 5 {
            let lines: Vec<String> = fitted.lines[c].iter().map(|l| format!("{l:.1}")).collect();
            println!("        ([{}], {:.2}),", lines.join(", "), fitted.widths[c]);
        }
        let c = 10 + side;
        let lines: Vec<String> = fitted.lines[c][..3].iter().map(|l| format!("{l:.1}")).collect();
        println!("    notrump: ([{}], {:.2})", lines.join(", "), fitted.widths[c]);
    }
    for c in (0..sides).flat_map(|side| (5 * side..5 * side + 5).chain([10 + side])) {
        for level in 0..levels(c) {
            most.0 = most.0.max((fitted.lines[c][level] - now.lines[c][level]).abs());
        }
        most.1 = most.1.max((fitted.widths[c] - now.widths[c]).abs());
    }
    println!("    most a line differs from the formula's: {:.2} points; a width: {:.3}", most.0, most.1);
}

/// The points by which real play moves the lines of `fitted`: for each
/// question of `groups` in a column of `columns`, the chance of making when
/// the declarer loses a trick with the chance `loss` is that of the level
/// one up with that chance and its own otherwise, and the shift fitted to
/// those chances by maximum likelihood.  The top level of each column has
/// no level above it and is left out.
fn real_play_shift(fitted: &Fitted, groups: &[Group], columns: std::ops::Range<usize>, loss: f64) -> f64 {
    let likelihood = |shift: f64| -> f64 {
        groups
            .par_iter()
            .filter(|g| columns.contains(&usize::from(g.key.column)) && usize::from(g.key.level) + 1 < levels(usize::from(g.key.column)))
            .map(|g| {
                let (z, count) = fitted.z(&g.key);
                let c = usize::from(g.key.column);
                let w = fitted.widths[c];
                let above = (count - fitted.lines[c][usize::from(g.key.level) + 1]) / w;
                let real = (1.0 - loss) * normal(z) + loss * normal(above);
                let z = z - shift / w;
                g.count * (real * log_normal(z) + (1.0 - real) * log_normal(-z))
            })
            .sum()
    };
    let (mut lo, mut hi) = (0.0, 3.0);
    for _ in 0..60 {
        let (a, b) = (lo + 0.382 * (hi - lo), lo + 0.618 * (hi - lo));
        if likelihood(a) < likelihood(b) {
            lo = a;
        } else {
            hi = b;
        }
    }
    (lo + hi) / 2.0
}

/// Fits the points formula to the training deals (seed 2 to 4 mod 5) of
/// `TRICKS_DATA`, as `bid-data` writes them, and prints: high-card points
/// alone; the lines and widths of the whole count with the [`WEIGHTS`] it
/// uses, beside [`WHOLE`]; the weights left free, and what each part is
/// worth, the log loss lost by leaving it out; the points that real play
/// costs; and the pair count's lines, beside [`PAIR_SUIT`] and
/// [`PAIR_NOTRUMP`].
#[test]
#[ignore = "reads the data and fits for a minute or two"]
fn fit_points_formula() {
    let started = std::time::Instant::now();
    let deals = training_deals();
    let groups = whole_groups(&deals);
    println!("{} training deals, {} groups of questions, in {:.0} s", deals.len(), groups.len(), started.elapsed().as_secs_f64());
    let none = [[false; 5]; 4];
    let hcp = fit(&groups, Fitted::from_table(&HCP, [[0.0; 5]; 4]), none);
    println!("high-card points alone: log loss {:.5} a question", hcp.loss());
    let whole = fit(&groups, Fitted::from_table(&WHOLE, WEIGHTS), none);
    print_lines("the whole count, by the formula's weights", &whole, &WHOLE, 2);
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
    let suit = real_play_shift(&whole, &groups, 0..10, SUIT_EXPERT_LOSS);
    let notrump = real_play_shift(&whole, &groups, 10..12, NOTRUMP_EXPERT_LOSS);
    println!("real play costs {suit:.2} points at a suit (REAL_PLAY_SUIT is {REAL_PLAY_SUIT}) and {notrump:.2} at notrump (REAL_PLAY_NOTRUMP is {REAL_PLAY_NOTRUMP})");
    let pair = pair_groups(&deals);
    let table = Table { suit: [PAIR_SUIT, PAIR_SUIT], notrump: [PAIR_NOTRUMP, PAIR_NOTRUMP] };
    let pair = fit(&pair, Fitted::from_table(&table, WEIGHTS), none);
    print_lines("the pair count", &pair, &table, 1);
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}
