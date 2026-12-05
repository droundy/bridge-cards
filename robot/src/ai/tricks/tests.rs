use super::*;
use crate::ai::datagen::{game_in, parse_call, parse_seat, parse_system, STRAINS};
use crate::ai::ensemble::{closest, Replay, OVERSAMPLE};
use crate::ai::fitting::{self, Network};
use crate::BiddingSystem;
use rand::rngs::StdRng;
use rand::{Rng, SeedableRng};
use rayon::prelude::*;

#[test]
fn scores_are_the_duplicate_scores() {
    let spades = Some(Suit::Spades);
    assert_eq!(420, score(4, spades, false, 10));
    assert_eq!(450, score(4, spades, false, 11));
    assert_eq!(400, score(3, None, false, 9));
    assert_eq!(110, score(2, spades, false, 8));
    assert_eq!(470, score(2, spades, true, 8));
    assert_eq!(400, score(5, Some(Suit::Clubs), false, 11));
    assert_eq!(980, score(6, spades, false, 12));
    assert_eq!(-50, score(4, spades, false, 9));
    assert_eq!(-500, score(5, Some(Suit::Diamonds), true, 8));
    assert_eq!(-800, score(5, Some(Suit::Diamonds), true, 7));
    assert_eq!([0, 1, 2, 12, -9], [imps(10), imps(20), imps(60), imps(620), imps(-420)]);
}

/// A seat's knowledge, by the hand and the calls before.
fn knowledge(hand: &str, history: &str, seat: Seat) -> Knowledge {
    let bids: Vec<Bid> = history.split_whitespace().map(|c| parse_call(c).unwrap()).collect();
    Knowledge::new(&BiddingSystem::Sayc.convention(), Seat::South, &bids, seat, hand.parse().unwrap())
}

#[test]
fn knowledge_comes_from_the_calls_before() {
    // North hears South open 1N and East pass.
    let north = knowledge("S KQ852 H 93 D K74 C 852", "1N P", Seat::North);
    assert_eq!((1, 0, 0), (north.opener, north.calls.0, north.calls.1 - 1));
    assert!(north.partner.0.hcp >= 15 && north.partner.1.hcp <= 17, "{:?}", north.partner);
    // Nothing is known before any call.
    let first = knowledge("S KQ852 H 93 D K74 C 852", "", Seat::South);
    assert_eq!(3, first.opener);
    assert_eq!(0, first.partner.0.hcp);
}

#[test]
fn points_are_shown_in_any_count() {
    // SAYC shows an opening of one of a suit in points with long cards, and
    // a raise in points with short cards, but they are all points.
    let north = knowledge("S KQ852 H 93 D K74 C 852", "1H P", Seat::North);
    assert_eq!((0, 37), (north.partner.0.hcp, north.partner.1.hcp));
    assert_eq!((13, 21), Knowledge::points(&north.partner));
    let south = knowledge("S A852 H AKJ93 D K4 C 85", "1H P 2H P", Seat::South);
    assert_eq!((6, 9), Knowledge::points(&south.partner));
    let east = knowledge("S A852 H AKJ93 D K4 C 85", "1N", Seat::East);
    assert_eq!((15, 17), Knowledge::points(&east.left));
}

#[test]
fn each_side_has_its_least_points_by_its_looser_hand() {
    // A 15-17 notrump on the right, and 10 points of my own: when the
    // opponents declare they have 15 and are known within 6 points only if
    // partner is too, which is not so, and we have 10 with partner unknown.
    let west = knowledge("S AK52 H QJ93 D 84 C 852", "1N", Seat::West);
    assert_eq!(10, west.hand.values().hcp);
    let entries = Shape::Shared.entries(&west, None, Declarer::Right);
    assert_eq!(2 * DECLARING + 15, entries[0] as usize, "theirs: 15, one hand unknown");
    assert_eq!(CLASSES * DECLARING + 2 * DEFENDING + 10, entries[1] as usize, "ours: 10, partner unknown");
    let entries = Shape::Shared.entries(&west, None, Declarer::Me);
    assert_eq!(2 * DECLARING + 10, entries[0] as usize);
    assert_eq!(CLASSES * DECLARING + 2 * DEFENDING + 15, entries[1] as usize);
    // The defending side's known trumps: in spades against our four (and
    // none from partner), and against them, whose notrump shows two.
    let trumps = SHARED_SIZES[..9].iter().sum::<usize>();
    let entries = Shape::Shared.entries(&west, Some(Suit::Spades), Declarer::Right);
    assert_eq!(trumps + 4, *entries.last().unwrap() as usize);
    let entries = Shape::Shared.entries(&west, Some(Suit::Spades), Declarer::Me);
    assert_eq!(trumps + 2, *entries.last().unwrap() as usize);
    assert_eq!(0, class(0));
    assert_eq!(0, class(2));
    assert_eq!(1, class(12));
    assert_eq!(2, class(24));
}

#[test]
fn every_entry_is_in_its_kinds_tables() {
    for hand in ["S AKQJT98765432 H - D - C -", "S - H - D AKQJT98765432 C -", "S AKQ2 H AKQ D AKQ C AKQ"] {
        let north = knowledge(hand, "1N P", Seat::North);
        for shape in Shape::ALL {
            for declarer in Declarer::ALL {
                for strain in STRAINS {
                    let range = shape.kind_entries(kind(strain, declarer));
                    for e in shape.entries(&north, strain, declarer) {
                        assert!(range.contains(&(e as usize)), "{shape:?} {e}");
                    }
                }
            }
        }
    }
}

#[test]
fn the_exact_shape_sees_each_side_from_the_declarers() {
    // 10 points and four spades, opposite 13 points and four spades.
    let me: Cards = "S AK52 H QJ93 D 84 C 852".parse().unwrap();
    let partner: Cards = "S QJ43 H K2 D AK75 C 643".parse().unwrap();
    let exact = Knowledge::exact(me, partner);
    let spades = Some(Suit::Spades);
    let points = Shape::Exact(Count::Hcp, Extras::NONE);
    assert_eq!(vec![(23 * FITS + 8 - 3) as u32], points.entries(&exact, spades, Declarer::Me));
    assert_eq!(vec![(17 * FITS + 5 - 3) as u32], points.entries(&exact, spades, Declarer::Left), "theirs: 17 points and 5 trumps");
    assert_eq!(vec![(41 * FITS + 23) as u32], points.entries(&exact, None, Declarer::Partner));
    // In lhcp the opponents' points are ours, in their side's own tables.
    let lhcp = Shape::Exact(Count::Lhcp, Extras::NONE);
    assert_eq!(vec![(23 * FITS + 8 - 3) as u32], lhcp.entries(&exact, spades, Declarer::Me));
    assert_eq!(vec![((46 + 23) * FITS + 5 - 3) as u32], lhcp.entries(&exact, spades, Declarer::Right));
    // One short-suit point (the doubleton diamond) with four trumps, as
    // the declaring side and as defenders.
    let short = Shape::Exact(Count::Hcp, Extras(2));
    let start = 41 * FITS + 41;
    assert_eq!(start + 7 + 4, short.entries(&exact, spades, Declarer::Me)[1] as usize);
    assert_eq!(start + (7 + 1) * 7 + 4, short.entries(&exact, spades, Declarer::Left)[1] as usize);
    // shcp less hcp is 1 (the doubleton diamond), with four trumps, and at
    // notrump; when the opponents declare, in their side's tables.
    let shcp = Shape::Exact(Count::Hcp, Extras(8));
    let start = 41 * FITS + 41;
    assert_eq!(start + 2 * 7 + 4, shcp.entries(&exact, spades, Declarer::Me)[1] as usize);
    assert_eq!(start + (SHCP + 2) * 7 + 4, shcp.entries(&exact, spades, Declarer::Left)[1] as usize);
    assert_eq!(start + 2 * SHCP * 7 + 2, shcp.entries(&exact, None, Declarer::Me)[1] as usize);
    // The switched count: shcp less hcp with four spades, but with two
    // diamonds only the unprotected high cards, of which there are none.
    let switched = Shape::Exact(Count::Hcp, Extras(16));
    assert_eq!(start + (3 + 1) * 7 + 4, switched.entries(&exact, spades, Declarer::Me)[1] as usize);
    assert_eq!(start + 3 * 7 + 2, switched.entries(&exact, Some(Suit::Diamonds), Declarer::Me)[1] as usize);
    assert_eq!(start + 2 * SWITCHED * 7 + 2, switched.entries(&exact, None, Declarer::Me)[1] as usize);
    // shcp less hcp at notrump alone.
    let notrump = Shape::Exact(Count::Hcp, Extras(32));
    assert_eq!(vec![(41 * FITS + 17) as u32, (start + SHCP + 2) as u32], notrump.entries(&exact, None, Declarer::Left));
    assert_eq!(1, notrump.entries(&exact, spades, Declarer::Left).len());
    // Names read back.
    for name in ["exact", "exact+short+top", "exact-lhcp+unprotected+top", "exact+top+shcp", "exact+top+switched", "exact+unprotected+short+top+ntshcp"] {
        assert_eq!(name, Shape::from_name(name).unwrap().name());
    }
    assert_eq!(Some(Shape::Exact(Count::Hcp, Extras(6))), Shape::from_name("exact+short+top"));
    assert_eq!(None, Shape::from_name("exact+stops"));
}

#[test]
fn stoppers_are_counted_as_players_count_them() {
    let suit = Suit::Spades;
    for (held, stopped) in [("S A", true), ("S K2", true), ("S K", false), ("S Q32", true), ("S Q2", false), ("S J432", true), ("S T9876", false)] {
        let cards: Cards = format!("{held} H - D - C -").parse().unwrap();
        assert_eq!(stopped, stops(cards, suit), "{held}");
    }
}

#[test]
fn a_model_reads_back_what_it_wrote() {
    let mut rng = StdRng::seed_from_u64(1);
    let weights: [[f64; 14]; KINDS] = std::array::from_fn(|kind| std::array::from_fn(|k| (k * kind + 1) as f64));
    let forms = [Form::Gaussian, Form::Tree(Tree::counting_up()), Form::Tree(Tree::counting_down()), Form::Tree(Tree::balanced(&weights))];
    for (form, shape) in forms.into_iter().flat_map(|f| Shape::ALL.map(|s| (f, s))) {
        let model = TricksModel { form, shape, params: (0..form.size(shape)).map(|_| rng.gen_range(-0.1..0.1)).collect() };
        let back = TricksModel::from_text(&model.to_text()).unwrap();
        assert_eq!((model.form, model.shape, &model.params), (back.form, back.shape, &back.params));
        let north = knowledge("S KQ852 H 93 D K74 C 852", "1N P", Seat::North);
        let chances = back.chances(&north, Some(Suit::Spades), Declarer::Me);
        assert!((chances.iter().sum::<f64>() - 1.0).abs() < 1e-12);
        assert!((back.at_least(&north, Some(Suit::Spades), Declarer::Me, 0) - 1.0).abs() < 1e-12);
    }
}

/// A question with its answer: the entries of `s`, the kind, the tricks
/// that the declarer's side took, and the question's weight in a fit.
struct Row {
    entries: Vec<u32>,
    kind: u8,
    tricks: u8,
    weight: f32,
}

/// Which suit contracts a fit weighs less: those where, by what the seat
/// knows, the declaring side is not known to have a fit of eight or more,
/// or cannot have one.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum NoFit {
    Known,
    Possible,
}

/// The weight in a fit of the question of `declarer` in `strain` at
/// `knowledge`: `less` for a suit where the declaring side has no fit, by
/// `which`, and 1 for any other.
fn weight(knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer, less: Option<(NoFit, f32)>) -> f32 {
    let (Some(suit), Some((which, less))) = (strain, less) else { return 1.0 };
    let mine = knowledge.hand.in_suit(suit).len();
    let (least, most) = (knowledge.partner.0.length[suit] as usize, knowledge.partner.1.length[suit] as usize);
    let theirs_least = knowledge.left.0.length[suit] as usize + knowledge.right.0.length[suit] as usize;
    let theirs_most = (knowledge.left.1.length[suit] as usize + knowledge.right.1.length[suit] as usize).min(13 - mine - least.min(13 - mine));
    let fit = match (declarer.ours(), which) {
        (true, NoFit::Known) => mine + least >= 8,
        (true, NoFit::Possible) => mine + most >= 8,
        (false, NoFit::Known) => theirs_least >= 8,
        (false, NoFit::Possible) => theirs_most >= 8,
    };
    if fit { 1.0 } else { less }
}

/// What a fit maximizes for each question.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Loss {
    /// The log of the chance of the tricks taken.
    Likelihood,
    /// Less the ranked probability score of the chances of taking at least
    /// [`FEWEST`] to 13 tricks: the sum of the squares of each chance less 1
    /// if it was taken and 0 if not.
    Ranked,
}

/// The fewest tricks whose chance [`Loss::Ranked`] scores: how far a
/// contract goes down matters, from a game six down or a one-level contract
/// three down, but the chances of fewer tricks matter to no contract.
const FEWEST: usize = 4;

/// How [`objective`] holds a model's numbers back: `plain` on every number
/// and `smoothing` between a tree's neighbouring questions.
#[derive(Clone, Copy)]
struct Penalty {
    plain: f64,
    smoothing: f64,
}

/// The mean of `loss` over `rows` by `network`'s numbers, those of a model
/// of `form` and `shape`, less the penalty's `plain` over 2 times their sum of squares,
/// and its gradient; on `threads` threads.  A model of [`Form::Tree`] is
/// fitted only by [`Loss::Likelihood`], and its table entries are further
/// tied by `smoothing` over 2 times the sum of the squares of the
/// difference between each entry of the questions "at least s" and "at
/// least s + 1" of the same kind (an elastic energy along the questions,
/// or a Gaussian random walk as the prior): with no smoothing each question
/// is free, and with a great deal they all share their tables and differ
/// only in their intercepts, which are not smoothed.  The same `smoothing`
/// ties the neighbouring entries of the shape's own tables
/// ([`Shape::neighbours`]), in each set of them.
fn objective(loss: Loss, form: Form, shape: Shape, rows: &[Row], network: &Network, Penalty { plain: penalty, smoothing }: Penalty, threads: usize) -> (f64, Vec<f64>) {
    assert!(smoothing == 0.0 || form != Form::Gaussian || !shape.neighbours().is_empty(), "nothing to smooth");
    assert!(form == Form::Gaussian || loss == Loss::Likelihood, "a tree is fitted by its likelihood");
    let params = &network.params;
    let spread = shape.spread();
    let chunk = rows.len().div_ceil(threads.max(1)).max(1);
    let n: f64 = rows.iter().map(|r| f64::from(r.weight)).sum();
    let parts: Vec<(f64, Vec<f64>)> = std::thread::scope(|scope| {
        let handles: Vec<_> = rows
            .chunks(chunk)
            .map(|part| {
                scope.spawn(move || {
                    let mut gradient = vec![0.0; params.len()];
                    let mut value = 0.0;
                    for row in part {
                        let kind = row.kind as usize;
                        if let Form::Tree(tree) = form {
                            // Each question on the way to the tricks taken,
                            // answered yes if they were at least its `s`.
                            let w = f64::from(row.weight);
                            tree.walk(kind, row.tricks as usize, |j, yes| {
                                let x = question_exponent(&tree, shape, params, &row.entries, kind, j);
                                let softplus = |x: f64| x.max(0.0) + (-x.abs()).exp().ln_1p();
                                let chance = 1.0 / (1.0 + (-x).exp());
                                let (log, slope) = if yes { (-softplus(-x), 1.0 - chance) } else { (-softplus(x), -chance) };
                                value += w * log;
                                let g = w * slope / n;
                                gradient[QUESTIONS * spread + kind * QUESTIONS + j] += g;
                                let set = question_set(&tree, shape, kind, j);
                                for &e in &row.entries {
                                    gradient[set * spread + e as usize] += g;
                                }
                            });
                            continue;
                        }
                        let p = chances(form, shape, params, &row.entries, kind);
                        let y = row.tricks as usize;
                        let w = f64::from(row.weight);
                        // The slope of the row's value in each of the 14 exponents.
                        let slopes: [f64; 14] = match loss {
                            Loss::Likelihood => {
                                value += w * p[y].max(1e-300).ln();
                                std::array::from_fn(|k| f64::from(u8::from(k == y)) - p[k])
                            }
                            Loss::Ranked => {
                                // The chance of at least k tricks is the sum of
                                // p above k, and its slope in exponent m is
                                // p[m] ((m >= k) - at_least[k]).
                                let mut at_least = [0.0; 15];
                                for k in (0..14).rev() {
                                    at_least[k] = at_least[k + 1] + p[k];
                                }
                                let misses: [f64; 14] = std::array::from_fn(|k| if k >= FEWEST { at_least[k] - f64::from(u8::from(y >= k)) } else { 0.0 });
                                value -= w * misses.iter().map(|d| d * d).sum::<f64>();
                                std::array::from_fn(|m| (FEWEST..14).map(|k| -2.0 * misses[k] * p[m] * (f64::from(u8::from(m >= k)) - at_least[k])).sum())
                            }
                        };
                        let (mut ds, mut dv) = (0.0, 0.0);
                        for (k, slope) in slopes.iter().enumerate() {
                            let g = w * slope / n;
                            let t = coordinate(k);
                            gradient[2 * spread + kind * 14 + k] += g;
                            ds += g * t;
                            dv -= g * t * t;
                        }
                        for &e in &row.entries {
                            gradient[e as usize] += ds;
                            gradient[spread + e as usize] += dv;
                        }
                    }
                    (value / n, gradient)
                })
            })
            .collect();
        handles.into_iter().map(|h| h.join().unwrap()).collect()
    });
    let mut value = -0.5 * penalty * params.iter().map(|w| w * w).sum::<f64>();
    let mut gradient: Vec<f64> = params.iter().map(|w| -penalty * w).collect();
    // Neighbouring entries of the shape's tables, in each set of them.
    for set in 0..form.sets() {
        for (a, b) in shape.neighbours() {
            let (a, b) = (set * spread + a, set * spread + b);
            let d = params[b] - params[a];
            value -= 0.5 * smoothing * d * d;
            gradient[b] -= smoothing * d;
            gradient[a] += smoothing * d;
        }
    }
    if let (Form::Tree(tree), true) = (form, smoothing > 0.0) {
        // The shared shape's sets are the same for every kind, so they are
        // tied once.
        let kinds = if shape.shares_tables() { 1 } else { KINDS };
        for (kind, splits) in tree.0.iter().enumerate().take(kinds) {
            // The set of each split s, by its question's place in the preorder.
            let mut question = [0; QUESTIONS + 1];
            for (j, &s) in splits.iter().enumerate() {
                question[s as usize] = question_set(&tree, shape, kind, j);
            }
            for s in 1..QUESTIONS {
                let (a, b) = (question[s] * spread, question[s + 1] * spread);
                for e in shape.kind_entries(kind) {
                    let d = params[b + e] - params[a + e];
                    value -= 0.5 * smoothing * d * d;
                    gradient[b + e] -= smoothing * d;
                    gradient[a + e] += smoothing * d;
                }
            }
        }
    }
    for (v, g) in parts {
        value += v;
        gradient.iter_mut().zip(g).for_each(|(a, b)| *a += b);
    }
    (value, gradient)
}

#[test]
fn the_gradient_is_the_slope_of_the_likelihood() {
    let mut rng = StdRng::seed_from_u64(4);
    let balanced = Tree::balanced(&std::array::from_fn(|kind| std::array::from_fn(|k| (k * (kind + 1)) as f64 + 1.0)));
    for (shape, form, loss) in [
        (Shape::Full, Form::Gaussian, Loss::Likelihood),
        (Shape::Full, Form::Gaussian, Loss::Ranked),
        (Shape::Full, Form::Tree(Tree::counting_up()), Loss::Likelihood),
        (Shape::Full, Form::Tree(Tree::counting_down()), Loss::Likelihood),
        (Shape::Full, Form::Tree(balanced), Loss::Likelihood),
        (Shape::Shared, Form::Gaussian, Loss::Likelihood),
        (Shape::Shared, Form::Gaussian, Loss::Ranked),
        (Shape::Shared, Form::Tree(Tree::counting_down()), Loss::Likelihood),
        (Shape::Shared, Form::Tree(balanced), Loss::Likelihood),
        (Shape::Exact(Count::Hcp, Extras::ALL), Form::Gaussian, Loss::Likelihood),
        (Shape::Exact(Count::Lhcp, Extras::ALL), Form::Tree(Tree::counting_down()), Loss::Likelihood),
    ] {
        let spread = shape.spread();
        // Rows that look up the first entries of their kind's tables, so
        // that the shared shape's neighbouring least points are among them.
        let rows: Vec<Row> = (0..30)
            .map(|_| {
                let kind = rng.gen_range(0..KINDS);
                let entries = (0..5).map(|_| (shape.kind_entries(kind).start + rng.gen_range(0..40)) as u32).collect();
                Row { entries, kind: kind as u8, tricks: rng.gen_range(0..14), weight: rng.gen_range(0.05..1.0) }
            })
            .collect();
        let mut network = Network::new(form.size(shape), &[], 1);
        // Only the numbers that the rows use, so that the check is quick.
        let sets = match form {
            Form::Gaussian => 2,
            Form::Tree(_) => QUESTIONS,
        };
        let numbers = form.size(shape) - sets * spread;
        let used: Vec<usize> = rows
            .iter()
            .flat_map(|r| r.entries.iter().flat_map(|&e| (0..sets).map(move |set| set * spread + e as usize)))
            .chain((0..numbers).map(|i| sets * spread + i))
            .collect();
        for &i in &used {
            network.params[i] = rng.gen_range(-0.3..0.3);
        }
        // Smoothing as well, where the model has neighbours to smooth.
        let smoothing = if form == Form::Gaussian && shape.neighbours().is_empty() { 0.0 } else { 0.3 };
        let (_, gradient) = objective(loss, form, shape, &rows, &network, Penalty { plain: 0.01, smoothing }, 2);
        for &i in used.iter().step_by(7) {
            let (mut up, mut down) = (network.clone(), network.clone());
            up.params[i] += 1e-6;
            down.params[i] -= 1e-6;
            let slope = (objective(loss, form, shape, &rows, &up, Penalty { plain: 0.01, smoothing }, 1).0 - objective(loss, form, shape, &rows, &down, Penalty { plain: 0.01, smoothing }, 1).0) / 2e-6;
            assert!((slope - gradient[i]).abs() < 1e-6, "{shape:?} {form:?} {loss:?} {i}: {slope} and {}", gradient[i]);
        }
    }
}

/// A moment of the auction of a deal of the data: what the seat to call
/// knows, and the tricks that each declarer (from that seat) took in each of
/// [`STRAINS`], and whether the seat's side won the auction (`None` if
/// it was passed out).
struct Point {
    seed: u64,
    knowledge: Knowledge,
    tricks: [[u8; 5]; 4],
    won: Option<bool>,
    /// Partner's real hand.
    partner: Cards,
    /// The seat, the dealer, the calls before the moment, and the system
    /// they were made by.
    seat: Seat,
    dealer: Seat,
    history: Vec<Bid>,
    system: BiddingSystem,
    /// How many moments the deal's auction has to choose from.
    moments: usize,
}

/// What a fit tells the seat of partner's hand.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Partner {
    /// What the auction has shown.
    Shown,
    /// What the auction has shown, but their real high-card points as the
    /// points shown.
    Actual,
    /// Their hand counted exactly, and nothing of the opponents
    /// ([`Knowledge::exact`]).
    Exact,
}

/// Up to `per_deal` moments of the auction (each a call but the last three
/// passes, chosen at random by the deal's seed) of each deal of `line`,
/// with what the seat knows of partner by `partner`.
fn points_of(line: &str, per_deal: usize, partner: Partner) -> Vec<Point> {
    let record: serde_json::Value = serde_json::from_str(line).unwrap();
    let seed = record["seed"].as_u64().unwrap();
    let system = parse_system(record["system"].as_str().unwrap()).unwrap();
    let dealer = parse_seat(record["dealer"].as_str().unwrap()).unwrap();
    let bids: Vec<Bid> = record["auction"].as_str().unwrap().split(' ').map(|c| parse_call(c).unwrap()).collect();
    let hand = |seat: Seat| record["hands"][seat.name()].as_str().unwrap().parse::<Cards>().unwrap();
    let taken = |seat: Seat, s: usize| record["tricks"][seat.name()][s].as_u64().unwrap() as u8;
    let table = system.convention();
    let mut rng = StdRng::seed_from_u64(seed ^ 0x7ac1);
    let winner = bids.iter().rposition(|b| b.is_contract()).map(|i| dealer + i);
    let mut moments: Vec<usize> = (0..bids.len() - 3).collect();
    let mut out = Vec::new();
    while out.len() < per_deal && !moments.is_empty() {
        let i = moments.swap_remove(rng.gen_range(0..moments.len()));
        let seat = dealer + i;
        let mut knowledge = match partner {
            Partner::Exact => Knowledge::exact(hand(seat), hand(seat + 2)),
            _ => Knowledge::new(&table, dealer, &bids[..i], seat, hand(seat)),
        };
        if partner == Partner::Actual {
            let hcp = hand(seat + 2).values().hcp;
            for bound in [&mut knowledge.partner.0, &mut knowledge.partner.1] {
                (bound.hcp, bound.lhcp, bound.shcp) = (hcp, hcp, hcp);
            }
        }
        let tricks = Declarer::ALL.map(|d| std::array::from_fn(|s| taken(d.seat(seat), s)));
        out.push(Point {
            seed,
            knowledge,
            tricks,
            won: winner.map(|w| w == seat || w == seat + 2),
            partner: hand(seat + 2),
            seat,
            dealer,
            history: bids[..i].to_vec(),
            system,
            moments: bids.len() - 3,
        });
    }
    out
}

/// The twenty questions of a moment, with their answers, for a model of
/// `shape`; with `winners`, only those of the side that won the auction.
fn rows_of(shape: Shape, point: &Point, less: Option<(NoFit, f32)>, winners: bool) -> impl Iterator<Item = Row> + '_ {
    Declarer::ALL.into_iter().filter(move |d| !winners || point.won == Some(d.ours())).flat_map(move |declarer| {
        let d = declarer as usize;
        STRAINS.into_iter().enumerate().map(move |(s, strain)| Row {
            entries: shape.entries(&point.knowledge, strain, declarer),
            kind: kind(strain, declarer) as u8,
            tricks: point.tricks[d][s],
            weight: weight(&point.knowledge, strain, declarer, less),
        })
    })
}

/// Fits a model of tricks of the form `TRICKS_FORM` (`gaussian`, or a tree
/// of questions: `up`, `down`, or `balanced` by the counts of the fit)
/// and the shape `TRICKS_SHAPE` (`full` or `small`) to the deals of `TRICKS_DATA` (comma-separated
/// files of `bid-data`), at most `TRICKS_DEALS` of them (all), with
/// `TRICKS_POINTS` (1) moments of each deal's auction; and evaluates it.  The
/// deals whose seed is 0 mod 5 are kept for the test and those 1 mod 5 choose
/// the penalty among `TRICKS_PENALTY` (comma-separated) and, for a tree, the
/// smoothing of its questions among `TRICKS_SMOOTH` (0), each pair fitted from the
/// largest down, each from the last, by L-BFGS until the gradient is below
/// `PLAY_CONVERGE` (1e-7) or for `PLAY_STEPS` (2000) steps, on `PLAY_THREADS`
/// (8) threads, by `TRICKS_LOSS` (`likelihood`, or `ranked` for the ranked
/// probability score of the chances of at least 4 to 13 tricks), from the
/// model in `TRICKS_START` if given, with the questions of suits where the
/// declaring side has no fit weighed by `TRICKS_NO_FIT`: `known:WEIGHT` (no
/// fit known, by default `known:0.05`), `possible:WEIGHT` (none possible)
/// or `none` (all weighed alike).  No one bids those suits, so their
/// questions matter less, and with them weighed alike the model is too flat
/// on major-suit games with a known fit; the weight hardly matters between
/// 1/5 and 1/100.  With `TRICKS_SIDE=winners` (rather than `all`), only
/// the contracts of the side that won the real auction are fitted and
/// tested, and the choices of contract only where the seat's side won it.
/// With `TRICKS_PARTNER=actual` (rather than `shown`), partner's points are
/// known exactly, to tell what game needs from what the auction tells; with
/// `exact`, which the exact shape needs, partner's whole hand is counted
/// exactly and nothing is known of the opponents ([`Knowledge::exact`]).
/// With `TRICKS_EXPERTS=1`, the choices of contract are made by the chances
/// when experts play ([`super::as_experts_play`]), for a model fitted to
/// double dummy after the lead.
/// The model is written to `TRICKS_OUT`,
/// if given; with
/// `TRICKS_MODEL`, a model already fitted is read instead.  The test
/// reports the log-likelihood per question beside that of the tricks of each
/// kind of question alone, how well the chance of making game is
/// calibrated (for every game, and for the major-suit games and 3N where
/// the side has a known fit), how a choice of game by the model's expected
/// score does beside simple rules and the best choice there was, and
/// whether it bids game or a part score better than a count of points, at
/// every moment and where partner has limited their hand to a range of 4
/// points or fewer; and, for each count, partner's real points and how
/// often game makes, since where partner has not limited their hand their
/// least is far below what they hold.
#[test]
#[ignore = "fits a model for minutes"]
fn fit_tricks_model() {
    let var = |name: &str, default: &str| std::env::var(name).unwrap_or_else(|_| default.to_string());
    let data = std::env::var("TRICKS_DATA").expect("TRICKS_DATA");
    let shape_name = var("TRICKS_SHAPE", "full");
    let shape = Shape::from_name(&shape_name).expect("TRICKS_SHAPE is full, small, small-hcp, small-lhcp, small-shcp, small-classic, shared, or exact or exact-lhcp with +unprotected, +short, +top, +shcp, +switched or +ntshcp");
    let form_name = var("TRICKS_FORM", "gaussian");
    assert!(["gaussian", "up", "down", "balanced"].contains(&form_name.as_str()), "TRICKS_FORM is gaussian, up, down or balanced");
    let loss = match var("TRICKS_LOSS", "likelihood").as_str() {
        "likelihood" => Loss::Likelihood,
        "ranked" => Loss::Ranked,
        other => panic!("TRICKS_LOSS is likelihood or ranked, not {other}"),
    };
    let less: Option<(NoFit, f32)> = Some(var("TRICKS_NO_FIT", "known:0.05")).filter(|v| v != "none").map(|v| {
        let (which, less) = v.split_once(':').expect("TRICKS_NO_FIT is known:WEIGHT, possible:WEIGHT or none");
        let which = match which {
            "known" => NoFit::Known,
            "possible" => NoFit::Possible,
            other => panic!("TRICKS_NO_FIT is known or possible, not {other}"),
        };
        (which, less.parse().unwrap())
    });
    let deals: usize = var("TRICKS_DEALS", "1000000000").parse().unwrap();
    let per_deal: usize = var("TRICKS_POINTS", "1").parse().unwrap();
    let threads: usize = var("PLAY_THREADS", "8").parse().unwrap();
    let tolerance: f64 = var("PLAY_CONVERGE", "1e-7").parse().unwrap();
    let steps: usize = var("PLAY_STEPS", "2000").parse().unwrap();
    let mut penalties: Vec<f64> = var("TRICKS_PENALTY", "1e-5,3e-6,1e-6,3e-7").split(',').map(|p| p.trim().parse().unwrap()).collect();
    penalties.sort_by(|a, b| b.total_cmp(a));
    let mut smoothings: Vec<f64> = var("TRICKS_SMOOTH", "0").split(',').map(|p| p.trim().parse().unwrap()).collect();
    smoothings.sort_by(|a, b| b.total_cmp(a));
    assert!(form_name != "gaussian" || smoothings == [0.0] || !shape.neighbours().is_empty(), "TRICKS_SMOOTH is for a tree or the shared shape");
    let started = std::time::Instant::now();
    let lines: Vec<String> = data
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .take(deals)
        .collect();
    let partner = match var("TRICKS_PARTNER", "shown").as_str() {
        "shown" => Partner::Shown,
        "actual" => Partner::Actual,
        "exact" => Partner::Exact,
        other => panic!("TRICKS_PARTNER is shown, actual or exact, not {other}"),
    };
    assert!(!matches!(shape, Shape::Exact(..)) || partner == Partner::Exact, "the exact shape is fitted with TRICKS_PARTNER=exact");
    let points: Vec<Point> = lines.par_iter().flat_map_iter(|line| points_of(line, per_deal, partner)).collect();
    drop(lines);
    let part = |p: &Point| p.seed % 5;
    let winners = match var("TRICKS_SIDE", "all").as_str() {
        "all" => false,
        "winners" => true,
        other => panic!("TRICKS_SIDE is all or winners, not {other}"),
    };
    let rows = |which: u64| -> Vec<Row> {
        points.iter().filter(|p| part(p) == which || (which == 2 && part(p) > 2)).flat_map(|p| rows_of(shape, p, less, winners)).collect()
    };
    // The moments that the seat's side declares in, for the tests of its
    // choices: all, or with `winners` those where it won the auction.
    let declaring = |p: &&Point| !winners || p.won == Some(true);
    let (train, held, test) = (rows(2), rows(1), rows(0));
    println!(
        "{} moments of {} deals: {} questions to fit, {} to choose the penalty, {} to test, in {:.0} s",
        points.len(),
        points.len() / per_deal.max(1),
        train.len(),
        held.len(),
        test.len(),
        started.elapsed().as_secs_f64()
    );
    // Each kind's tricks alone, from the rows fitted.
    let mut counts = vec![[1.0f64; 14]; KINDS];
    for row in &train {
        counts[row.kind as usize][row.tricks as usize] += 1.0;
    }
    let alone: Vec<[f64; 14]> = counts.iter().map(|c| c.map(|x| x / c.iter().sum::<f64>())).collect();
    // The form, a balanced tree by the weights of the counts fitted.
    let mut weights = [[0.0f64; 14]; KINDS];
    for row in &train {
        weights[row.kind as usize][row.tricks as usize] += f64::from(row.weight);
    }
    let form = match form_name.as_str() {
        "gaussian" => Form::Gaussian,
        "up" => Form::Tree(Tree::counting_up()),
        "down" => Form::Tree(Tree::counting_down()),
        _ => Form::Tree(Tree::balanced(&weights)),
    };
    // A model already fitted (TRICKS_MODEL), or one fitted here.
    let model = if let Ok(path) = std::env::var("TRICKS_MODEL") {
        let model = TricksModel::from_text(&std::fs::read_to_string(&path).unwrap()).expect("TRICKS_MODEL");
        assert_eq!((model.form.name(), model.shape), (form.name(), shape), "TRICKS_FORM and TRICKS_SHAPE are those of TRICKS_MODEL");
        model
    } else {
        // From a fitted model (TRICKS_START), or from nothing.
        let mut network = Network::new(form.size(shape), &[], 1);
        let mut form = form;
        if let Ok(path) = std::env::var("TRICKS_START") {
            let start = TricksModel::from_text(&std::fs::read_to_string(&path).unwrap()).expect("TRICKS_START");
            assert_eq!((start.form.name(), start.shape), (form.name(), shape), "TRICKS_FORM and TRICKS_SHAPE are those of TRICKS_START");
            network.params = start.params;
            form = start.form;
        }
        if let Form::Tree(tree) = form {
            println!("the tree of each kind, its questions in preorder: {:?}", tree.0);
        }
        let mut best = (f64::MIN, 0.0, 0.0, network.clone());
        for &penalty in &penalties {
            for &smoothing in &smoothings {
                let started = std::time::Instant::now();
                let (fit, how) = fitting::climb(network, &|n: &Network| objective(loss, form, shape, &train, n, Penalty { plain: penalty, smoothing }, threads), tolerance, steps, None);
                let held_out = objective(loss, form, shape, &held, &fit, Penalty { plain: 0.0, smoothing: 0.0 }, threads).0;
                println!(
                    "penalty {penalty:.0e}, smoothing {smoothing:.0e}: held out {held_out:.4} a question, fitted {:.4} ({} steps, largest gradient {:.1e}, {:.0} s)",
                    how.end,
                    how.steps,
                    how.gradient,
                    started.elapsed().as_secs_f64()
                );
                if held_out > best.0 {
                    best = (held_out, penalty, smoothing, fit.clone());
                }
                network = fit;
            }
        }
        println!("chose penalty {:.0e}, smoothing {:.0e}", best.1, best.2);
        let model = TricksModel { form, shape, params: best.3.params };
        if let Ok(path) = std::env::var("TRICKS_OUT") {
            std::fs::write(&path, model.to_text()).unwrap();
            println!("wrote {path}");
        }
        model
    };

    // The log-likelihood of the test's questions, by who declares and the strain.
    let names = ["I declare", "partner declares", "left declares", "right declares"];
    for (d, name) in names.iter().enumerate() {
        for notrump in [false, true] {
            let k = d * 2 + usize::from(notrump);
            let rows: Vec<&Row> = test.iter().filter(|r| r.kind as usize == k).collect();
            let n = rows.len() as f64;
            let ours: f64 = rows.iter().map(|r| chances(model.form, shape, &model.params, &r.entries, k)[r.tricks as usize].ln()).sum::<f64>() / n;
            let base: f64 = rows.iter().map(|r| alone[k][r.tricks as usize].ln()).sum::<f64>() / n;
            let square: f64 = rows
                .iter()
                .map(|r| {
                    let mean: f64 = chances(model.form, shape, &model.params, &r.entries, k).iter().enumerate().map(|(t, p)| t as f64 * p).sum();
                    (mean - r.tricks as f64).powi(2)
                })
                .sum::<f64>()
                / n;
            println!(
                "{name:>16}, {}: log-likelihood {ours:.4} a question, {base:.4} by the tricks alone; root mean square error {:.3} tricks",
                if notrump { "notrump" } else { "suit   " },
                square.sqrt()
            );
        }
    }

    // How well the chance of making game, when the seat's side declares, is calibrated.
    let tests: Vec<&Point> = points.iter().filter(|p| part(p) == 0).filter(declaring).collect();
    // Every game, and the major-suit games where the side has a known fit
    // of eight or more, or else 3N.
    let known_fit = |point: &Point, strain: Option<Suit>| {
        strain.is_some_and(|suit| suit >= Suit::Hearts && point.knowledge.hand.in_suit(suit).len() + point.knowledge.partner.0.length[suit] as usize >= 8)
    };
    for (title, which) in [
        ("every game", &(|_: &Point, _: Option<Suit>| true) as &dyn Fn(&Point, Option<Suit>) -> bool),
        ("major-suit games with a known fit", &known_fit),
        ("3N where the side has a known major fit", &|point: &Point, strain: Option<Suit>| strain.is_none() && (known_fit(point, Some(Suit::Hearts)) || known_fit(point, Some(Suit::Spades)))),
    ] {
        let mut bins = [(0.0f64, 0.0f64, 0usize); 10];
        for point in &tests {
            for (d, declarer) in [Declarer::Me, Declarer::Partner].into_iter().enumerate() {
                for (s, strain) in STRAINS.into_iter().enumerate().filter(|&(_, strain)| which(point, strain)) {
                    let need = game_in(strain).level().unwrap() + 6;
                    let p = model.at_least(&point.knowledge, strain, declarer, need);
                    let bin = ((p * 10.0) as usize).min(9);
                    bins[bin].0 += p;
                    bins[bin].1 += f64::from(u8::from(point.tricks[d][s] as usize >= need));
                    bins[bin].2 += 1;
                }
            }
        }
        println!("the chance of making game by the model, against how often it made, {title}:");
        for (b, (p, made, n)) in bins.iter().enumerate() {
            if *n > 0 {
                println!("    {:.1}-{:.1}: {n:>9} games, predicted {:.3}, made {:.3}", b as f64 / 10.0, (b + 1) as f64 / 10.0, p / *n as f64, made / *n as f64);
            }
        }
    }

    // With `TRICKS_EXPERTS=1` the choices below are made by the chances when
    // experts play (`as_experts_play`); the calibration above, and the
    // scores the choices are judged by, are the data's.
    let experts = var("TRICKS_EXPERTS", "0") == "1";
    let chances_for = |knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer| {
        if experts { model.chances_by_experts(knowledge, strain, declarer) } else { model.chances(knowledge, strain, declarer) }
    };
    // Choosing a game for the seat's side: each strain's game, declared by
    // the seat or by its partner.
    let options: Vec<(Declarer, usize)> = [Declarer::Me, Declarer::Partner].into_iter().flat_map(|d| (0..5).map(move |s| (d, s))).collect();
    let actual = |point: &Point, (d, s): (Declarer, usize)| {
        let strain = STRAINS[s];
        score(game_in(strain).level().unwrap(), strain, false, point.tricks[d as usize][s] as usize)
    };
    let expected = |point: &Point, (d, s): (Declarer, usize)| -> f64 {
        let strain = STRAINS[s];
        let p = chances_for(&point.knowledge, strain, d);
        p.iter().enumerate().map(|(t, p)| p * score(game_in(strain).level().unwrap(), strain, false, t) as f64).sum()
    };
    // The rule: four of the major with the longest fit of eight or more that
    // the seat knows of, or else 3N, declared by the seat.
    let rule = |point: &Point| -> (Declarer, usize) {
        let k = &point.knowledge;
        let fit = |suit: Suit| k.hand.in_suit(suit).len() + k.partner.0.length[suit] as usize;
        match [(Suit::Spades, 3), (Suit::Hearts, 2)].into_iter().filter(|&(suit, _)| fit(suit) >= 8).max_by_key(|&(suit, _)| fit(suit)) {
            Some((_, s)) => (Declarer::Me, s),
            None => (Declarer::Me, 4),
        }
    };
    for (title, chosen) in [
        ("all moments", tests.clone()),
        (
            "moments where the side has shown 24 or more points",
            tests.iter().copied().filter(|p| p.knowledge.hand.values().hcp + Knowledge::points(&p.knowledge.partner).0 >= 24).collect::<Vec<_>>(),
        ),
    ] {
        let n = chosen.len() as f64;
        let mut totals = [0.0f64; 4];
        let mut differences = Vec::new();
        // The IMPs gained where the model, declaring itself, picks another
        // strain than the rule.
        let mut strain_only = Vec::new();
        let mut switches = std::collections::BTreeMap::new();
        for point in &chosen {
            let best_of = |options: &mut dyn Iterator<Item = (Declarer, usize)>| options.max_by(|&a, &b| expected(point, a).total_cmp(&expected(point, b))).unwrap();
            let model_choice = best_of(&mut options.iter().copied());
            let best = options.iter().map(|&o| actual(point, o)).max().unwrap();
            let scores = [actual(point, model_choice), actual(point, rule(point)), actual(point, (Declarer::Me, 4)), best];
            for (t, s) in totals.iter_mut().zip(scores) {
                *t += s as f64;
            }
            differences.push(imps(scores[0] - scores[1]) as f64);
            let mine = best_of(&mut (0..5).map(|s| (Declarer::Me, s)));
            if mine != rule(point) {
                strain_only.push(imps(actual(point, mine) - scores[1]) as f64);
                let entry = switches.entry((rule(point).1, mine.1)).or_insert((0usize, 0.0f64, 0.0f64, 0.0f64, [0.0f64; 4]));
                entry.0 += 1;
                entry.1 += f64::from(imps(actual(point, mine) - scores[1]));
                entry.2 += expected(point, mine) - expected(point, rule(point));
                entry.3 += f64::from(actual(point, mine) - scores[1]);
                for (i, (d, s)) in [rule(point), mine].into_iter().enumerate() {
                    let need = game_in(STRAINS[s]).level().unwrap() + 6;
                    entry.4[2 * i] += chances_for(&point.knowledge, STRAINS[s], d)[need..].iter().sum::<f64>();
                    entry.4[2 * i + 1] += f64::from(u8::from(point.tricks[d as usize][s] as usize >= need));
                }
            }
        }
        let (mean, error) = mean_and_error(&differences);
        let (strain_mean, strain_error) = mean_and_error(&strain_only);
        println!(
            "choosing a game, {title} ({}): mean score by the model {:.1}, by the major-fit rule {:.1}, always 3N {:.1}, the best {:.1}; the model gains {mean:.3} ({error:.3}) IMPs a choice over the rule",
            chosen.len(),
            totals[0] / n,
            totals[1] / n,
            totals[2] / n,
            totals[3] / n
        );
        println!(
            "    declaring it myself, the model picks another strain than the rule {:.1}% of the time, and gains {strain_mean:.3} ({strain_error:.3}) IMPs when it does",
            100.0 * strain_only.len() as f64 / n
        );
        let names = ["5C", "5D", "4H", "4S", "3N"];
        for ((from, to), (count, imps, hoped, got, makes)) in switches {
            let k = count as f64;
            println!(
                "        {} for {}: {count} times, {:.2} IMPs, expected {:+.0} points and got {:+.0}; {} predicted to make {:.2}, made {:.2}; {} {:.2}, {:.2}",
                names[to],
                names[from],
                imps / k,
                hoped / k,
                got / k,
                names[from],
                makes[0] / k,
                makes[1] / k,
                names[to],
                makes[2] / k,
                makes[3] / k
            );
        }
    }

    // Game or a part score, in the rule's strain, declared by the seat: the
    // model's choice against a count of points, the seat's and the least
    // that partner has shown; game is bid at the threshold that does best on
    // the deals that chose the penalty.  The seat's points are counted in
    // each way of [`Count`] but the parts, on the same moments: those where
    // the seat's high-card points and partner's least come to 12 to 30.
    let contract = |point: &Point, game: bool| {
        let s = rule(point).1;
        (if game { game_in(STRAINS[s]).level().unwrap() } else { 2 }, s)
    };
    let actual_at = |point: &Point, (level, s): (usize, usize)| score(level, STRAINS[s], false, point.tricks[0][s] as usize);
    let expected_at = |point: &Point, (level, s): (usize, usize)| -> f64 {
        let p = chances_for(&point.knowledge, STRAINS[s], Declarer::Me);
        p.iter().enumerate().map(|(t, p)| p * score(level, STRAINS[s], false, t) as f64).sum()
    };
    // The seat's points by `count` in the rule's strain: at a classic count
    // the seat counts `shcp` when it has three or more trumps but fewer than
    // partner has shown, and `lhcp` otherwise.
    let mine = |count: Count, point: &Point| -> u8 {
        let values = point.knowledge.hand.values();
        match count {
            Count::Parts | Count::Hcp => values.hcp,
            Count::Lhcp => values.lhcp,
            Count::Shcp => values.shcp,
            Count::Classic => match STRAINS[rule(point).1] {
                Some(trumps) => {
                    let length = point.knowledge.hand.in_suit(trumps).len();
                    if length >= 3 && length < point.knowledge.partner.0.length[trumps] as usize { values.shcp } else { values.lhcp }
                }
                None => values.lhcp,
            },
        }
    };
    let counts = [Count::Hcp, Count::Lhcp, Count::Shcp, Count::Classic];
    // Partner's least, and `bonus` more when neither opponent has shown any
    // points.
    let count_by = |c: usize, bonus: u8, point: &Point| {
        let silent = [&point.knowledge.left, &point.knowledge.right].iter().all(|shown| Knowledge::points(shown).0 == 0);
        f64::from(mine(counts[c], point) + Knowledge::points(&point.knowledge.partner).0 + if silent { bonus } else { 0 })
    };
    let by_count = |c: usize, bonus: u8, point: &Point, threshold: f64| actual_at(point, contract(point, count_by(c, bonus, point) >= threshold));
    let near = |point: &&Point| (12.0..=30.0).contains(&count_by(0, 0, point));
    let tuning: Vec<&Point> = points.iter().filter(|p| part(p) == 1).filter(declaring).filter(near).collect();
    let chosen: Vec<&Point> = tests.iter().copied().filter(near).collect();
    let ours: Vec<i32> = chosen
        .iter()
        .map(|point| {
            let game = expected_at(point, contract(point, true)) > expected_at(point, contract(point, false));
            actual_at(point, contract(point, game))
        })
        .collect();
    let over_game: Vec<f64> = chosen.iter().zip(&ours).map(|(point, &ours)| f64::from(imps(ours - actual_at(point, contract(point, true))))).collect();
    let (game_mean, game_error) = mean_and_error(&over_game);
    println!(
        "game or a part score, moments where the seat's points and partner's least come to 12 to 30 ({}): the model gains {game_mean:.3} ({game_error:.3}) IMPs a choice over always bidding game, and over the best count",
        chosen.len()
    );
    for (c, count) in counts.iter().enumerate() {
        for bonus in 0..=3 {
            let threshold = (10..=40)
                .map(f64::from)
                .max_by_key(|&t| tuning.iter().map(|p| i64::from(by_count(c, bonus, p, t))).sum::<i64>())
                .unwrap();
            let over: Vec<f64> =
                chosen.iter().zip(&ours).map(|(point, &ours)| f64::from(imps(ours - by_count(c, bonus, point, threshold)))).collect();
            let (mean, error) = mean_and_error(&over);
            let gains: Vec<f64> = chosen
                .iter()
                .map(|point| f64::from(imps(by_count(c, bonus, point, threshold) - actual_at(point, contract(point, true)))))
                .collect();
            let (gain, gain_error) = mean_and_error(&gains);
            println!(
                "    of {count:?} points, partner's least and {bonus} more when the opponents have shown none, which bids game at {threshold}: {mean:.3} ({error:.3}); the count gains {gain:.3} ({gain_error:.3}) over always bidding game"
            );
        }
    }

    // The count's threshold where partner has limited their hand to a range
    // of 4 points or fewer, so that their least is near what they hold.
    let limited = |point: &&Point| {
        let (least, most) = Knowledge::points(&point.knowledge.partner);
        most - least <= 4
    };
    let tuning_limited: Vec<&Point> = tuning.iter().copied().filter(limited).collect();
    let limited_at: Vec<(&Point, i32)> = chosen.iter().copied().zip(ours.iter().copied()).filter(|(p, _)| limited(p)).collect();
    let over_game: Vec<f64> = limited_at.iter().map(|&(point, ours)| f64::from(imps(ours - actual_at(point, contract(point, true))))).collect();
    let (game_mean, game_error) = mean_and_error(&over_game);
    println!("game or a part score where partner is limited ({}): the model gains {game_mean:.3} ({game_error:.3}) IMPs over always bidding game", limited_at.len());
    for bonus in 0..=3 {
        let threshold = (10..=40).map(f64::from).max_by_key(|&t| tuning_limited.iter().map(|p| i64::from(by_count(1, bonus, p, t))).sum::<i64>()).unwrap();
        let over: Vec<f64> = limited_at.iter().map(|&(point, ours)| f64::from(imps(ours - by_count(1, bonus, point, threshold)))).collect();
        let (mean, error) = mean_and_error(&over);
        println!("    of Lhcp points, partner's least and {bonus} more when the opponents have shown none, which bids game at {threshold}: the model gains {mean:.3} ({error:.3})");
    }

    // What a count means: for each count of `lhcp`, partner's least and 2
    // more when the opponents have shown none, the moments' real points,
    // how often game makes and how often the model bids it, apart for
    // moments where partner has shown a range of at most 4 points and the rest.
    for (title, limited) in [("partner limited to 4 points or fewer", true), ("partner not limited", false)] {
        println!("by count, {title}: count, moments, partner's least, partner's real hcp, my hcp, our real hcp, game makes, the model bids game");
        for c in 12..=30u8 {
            let at: Vec<&&Point> = chosen
                .iter()
                .filter(|p| count_by(1, 2, p) == f64::from(c))
                .filter(|p| {
                    let (least, most) = Knowledge::points(&p.knowledge.partner);
                    (most - least <= 4) == limited
                })
                .collect();
            if at.len() < 20 {
                continue;
            }
            let n = at.len() as f64;
            let mean = |f: &dyn Fn(&Point) -> f64| at.iter().map(|p| f(p)).sum::<f64>() / n;
            let need = |p: &Point| game_in(STRAINS[rule(p).1]).level().unwrap() + 6;
            println!(
                "    {c:>2} {:>6} {:>5.1} {:>5.1} {:>5.1} {:>5.1} {:>5.2} {:>5.2}",
                at.len(),
                mean(&|p| f64::from(Knowledge::points(&p.knowledge.partner).0)),
                mean(&|p| f64::from(p.partner.values().hcp)),
                mean(&|p| f64::from(p.knowledge.hand.values().hcp)),
                mean(&|p| f64::from(p.partner.values().hcp + p.knowledge.hand.values().hcp)),
                mean(&|p| f64::from(u8::from(p.tricks[0][rule(p).1] as usize >= need(p)))),
                mean(&|p| f64::from(u8::from(expected_at(p, contract(p, true)) > expected_at(p, contract(p, false))))),
            );
        }
    }
}

/// A feature of what the seat knows of a question, for
/// [`compare_tricks_models`]: its name, and its value.
type Feature = (&'static str, Box<dyn Fn(&Knowledge, Option<Suit>, Declarer) -> i64 + Sync>);

/// The features that [`compare_tricks_models`] sorts questions by: what the
/// small and the shared shapes read, and some that neither does.
fn features() -> Vec<Feature> {
    fn points(k: &Knowledge, who: usize) -> (i64, i64) {
        let (least, most) = Knowledge::points([&k.partner, &k.left, &k.right][who]);
        (i64::from(least), i64::from(most))
    }
    fn hcp(k: &Knowledge) -> i64 {
        i64::from(k.hand.values().hcp)
    }
    // A side's least points as the shared shape counts them, and its known
    // length in a suit.
    fn least(k: &Knowledge, ours: bool) -> i64 {
        if ours { hcp(k) + points(k, 0).0 } else { points(k, 1).0 + points(k, 2).0 }
    }
    fn length(k: &Knowledge, ours: bool, suit: Suit) -> i64 {
        if ours {
            (k.hand.in_suit(suit).len() + k.partner.0.length[suit] as usize) as i64
        } else {
            i64::from(k.left.0.length[suit]) + i64::from(k.right.0.length[suit])
        }
    }
    fn fit(k: &Knowledge, strain: Option<Suit>, ours: bool) -> i64 {
        match strain {
            Some(trumps) => length(k, ours, trumps),
            None => Suit::ALL.into_iter().map(|s| length(k, ours, s)).max().unwrap(),
        }
    }
    // A feature of the trump suit, -1 at notrump.
    fn trumps(strain: Option<Suit>, f: impl Fn(Suit) -> i64) -> i64 {
        strain.map_or(-1, f)
    }
    vec![
        ("strain", Box::new(|_, strain, _| strain.map_or(4, |s| Suit::ALL.iter().position(|&t| t == s).unwrap() as i64))),
        ("my hcp", Box::new(|k, _, _| hcp(k))),
        ("partner's least", Box::new(|k, _, _| points(k, 0).0)),
        ("partner's most / 2", Box::new(|k, _, _| points(k, 0).1.min(40) / 2)),
        ("partner's width / 2", Box::new(|k, _, _| (points(k, 0).1 - points(k, 0).0) / 2)),
        ("left's least", Box::new(|k, _, _| points(k, 1).0)),
        ("right's least", Box::new(|k, _, _| points(k, 2).0)),
        ("their least", Box::new(|k, _, _| points(k, 1).0 + points(k, 2).0)),
        ("their most / 3", Box::new(|k, _, _| (points(k, 1).1 + points(k, 2).1).min(60) / 3)),
        ("declaring side's least", Box::new(|k, _, d| least(k, d.ours()))),
        ("defending side's least", Box::new(|k, _, d| least(k, !d.ours()))),
        ("40 less defending side's least", Box::new(|k, _, d| 40 - least(k, !d.ours()))),
        ("declaring side's fit", Box::new(|k, strain, d| fit(k, strain, d.ours()))),
        ("declaring least / 3 x fit", Box::new(|k, strain, d| least(k, d.ours()) / 3 * 100 + fit(k, strain, d.ours()))),
        ("my hcp / 3 x partner's least / 3", Box::new(|k, _, _| hcp(k) / 3 * 100 + points(k, 0).0 / 3)),
        ("my trumps", Box::new(|k, strain, _| trumps(strain, |t| k.hand.in_suit(t).len() as i64))),
        ("partner's least trumps", Box::new(|k, strain, _| trumps(strain, |t| i64::from(k.partner.0.length[t])))),
        ("partner's most trumps", Box::new(|k, strain, _| trumps(strain, |t| i64::from(k.partner.1.length[t])))),
        ("their least trumps", Box::new(|k, strain, _| trumps(strain, |t| length(k, false, t)))),
        ("my trumps x partner's least", Box::new(|k, strain, _| trumps(strain, |t| k.hand.in_suit(t).len() as i64 * 100 + i64::from(k.partner.0.length[t])))),
        ("my trump honours AKQJ", Box::new(|k, strain, _| trumps(strain, |t| (11..=14).filter(|&r| k.hand.contains(Card::new(t, r))).count() as i64))),
        ("my longest", Box::new(|k, _, _| Suit::ALL.into_iter().map(|s| k.hand.in_suit(s).len() as i64).max().unwrap())),
        ("my shortest", Box::new(|k, _, _| Suit::ALL.into_iter().map(|s| k.hand.in_suit(s).len() as i64).min().unwrap())),
        ("my long points", Box::new(|k, _, _| i64::from(k.hand.values().lhcp - k.hand.values().hcp))),
        ("opener", Box::new(|k, _, _| i64::from(k.opener))),
        ("position", Box::new(|k, _, _| i64::from(k.position))),
        ("calls: ours x partner's", Box::new(|k, _, _| i64::from(k.calls.0) * 10 + i64::from(k.calls.1))),
    ]
}

/// Compares two fitted models of tricks, `TRICKS_A` and `TRICKS_B` (as
/// `fit_tricks_model` writes them), on the test deals of `TRICKS_DATA`
/// (seed 0 mod 5, a moment of each, as that test chooses them), to find
/// what one knows that the other does not.  For each group of questions (our
/// side's or theirs, a suit or notrump) and each of [`features`], how much
/// of each model's error in the mean tricks the feature's values account
/// for: the weighted mean over the values of the square of the mean error
/// in the questions of each value, leaving out values with fewer than 200
/// questions, beside the noise that alone would give.  A feature that
/// accounts for much more of A's error than of B's is one that A lacks.
/// Then the values of the features that tell most against A: the questions,
/// each model's mean error and how much more B's log-likelihood is.
/// Questions are weighed as the fit weighs them.
#[test]
#[ignore = "reads the data for a minute"]
fn compare_tricks_models() {
    let read = |name: &str| TricksModel::from_text(&std::fs::read_to_string(std::env::var(name).expect(name)).unwrap()).expect(name);
    let (a, b) = (read("TRICKS_A"), read("TRICKS_B"));
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .collect();
    // The exact shape is told partner's hand exactly, and so then is the other.
    let exact = [&a, &b].iter().any(|m| matches!(m.shape, Shape::Exact(..)));
    let partner = if exact { Partner::Exact } else { Partner::Shown };
    let points: Vec<Point> = lines.par_iter().flat_map_iter(|line| points_of(line, 1, partner)).filter(|p| p.seed % 5 == 0).collect();
    let features = features();
    // For each group, each feature, each value: the weight, and the weighted
    // sums of A's error, B's error, the square of A's, and B's gain in
    // log-likelihood.
    type Sums = std::collections::BTreeMap<i64, [f64; 5]>;
    let groups = ["our side, a suit", "our side, notrump", "their side, a suit", "their side, notrump"];
    let empty = || vec![vec![Sums::new(); features.len()]; groups.len()];
    let sums = points
        .par_iter()
        .fold(empty, |mut sums, point| {
            for declarer in Declarer::ALL {
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    let k = &point.knowledge;
                    let w = f64::from(weight(k, strain, declarer, Some((NoFit::Known, 0.05))));
                    let t = point.tricks[declarer as usize][s] as usize;
                    let (pa, pb) = (a.chances(k, strain, declarer), b.chances(k, strain, declarer));
                    let mean = |p: &[f64; 14]| p.iter().enumerate().map(|(t, p)| t as f64 * p).sum::<f64>();
                    let (ea, eb) = (t as f64 - mean(&pa), t as f64 - mean(&pb));
                    let gain = pb[t].max(1e-300).ln() - pa[t].max(1e-300).ln();
                    let group = 2 * usize::from(!declarer.ours()) + usize::from(strain.is_none());
                    for (f, (_, feature)) in features.iter().enumerate() {
                        let at = sums[group][f].entry(feature(k, strain, declarer)).or_insert([0.0; 5]);
                        for (x, y) in at.iter_mut().zip([w, w * ea, w * eb, w * ea * ea, w * gain]) {
                            *x += y;
                        }
                    }
                }
            }
            sums
        })
        .reduce(empty, |mut x, y| {
            for (gx, gy) in x.iter_mut().zip(y) {
                for (fx, fy) in gx.iter_mut().zip(gy) {
                    for (value, sy) in fy {
                        let sx = fx.entry(value).or_insert([0.0; 5]);
                        sx.iter_mut().zip(sy).for_each(|(a, b)| *a += b);
                    }
                }
            }
            x
        });
    for (g, group) in groups.iter().enumerate() {
        // Every feature has every question, so the first gives the totals.
        let total = sums[g][0].values().fold([0.0; 5], |mut t, s| {
            t.iter_mut().zip(s).for_each(|(a, b)| *a += b);
            t
        });
        let w = total[0];
        println!("\n{group}: weight {w:.0}, B gains {:.4} a question; mean error A {:.3}, B {:.3}; mean square error A {:.3}", total[4] / w, total[1] / w, total[2] / w, total[3] / w);
        // How much of each model's error a feature's values account for.
        let mut by: Vec<(f64, f64, f64, usize, usize)> = (0..features.len())
            .map(|f| {
                let kept: Vec<&[f64; 5]> = sums[g][f].values().filter(|s| s[0] >= 200.0).collect();
                let of = |i: usize| kept.iter().map(|s| s[i] * s[i] / s[0]).sum::<f64>() / w;
                // Each value's mean error has a variance of about the mean
                // square error over its weight.
                let noise = kept.len() as f64 * total[3] / w / w;
                (of(1), of(2), noise, kept.len(), f)
            })
            .collect();
        by.sort_by(|x, y| (y.0 - y.1).total_cmp(&(x.0 - x.1)));
        println!("{:>34} {:>6} {:>9} {:>9} {:>9}", "feature (by A's less B's)", "values", "A", "B", "noise");
        for &(ea, eb, noise, values, f) in &by {
            println!("{:>34} {values:>6} {ea:>9.5} {eb:>9.5} {noise:>9.5}", features[f].0);
        }
        for &(_, _, _, _, f) in by.iter().take(4) {
            println!("  {}: value, weight, mean error A, B, B's gain a question", features[f].0);
            for (value, s) in sums[g][f].iter().filter(|(_, s)| s[0] >= 200.0) {
                println!("    {value:>6} {:>8.0} {:>7.3} {:>7.3} {:>8.4}", s[0], s[1] / s[0], s[2] / s[0], s[4] / s[0]);
            }
        }
    }
}

#[test]
fn dealt_hands_fit_the_calls_and_come_again_from_a_seed() {
    // North hears South open 1N and East pass.
    let north = knowledge("S KQ852 H 93 D K74 C 852", "1N P", Seat::North);
    let deals = north.deals(&mut StdRng::seed_from_u64(3), 50);
    assert_eq!(50, deals.len());
    for deal in &deals {
        assert_eq!(north.hand, deal[0]);
        assert_eq!(Cards::ALL, deal.iter().fold(Cards::EMPTY, |all, &hand| all + hand));
        assert!(deal.iter().all(|hand| hand.len() == 13));
        assert!(north.fits(deal));
        assert!((15..=17).contains(&deal[2].values().hcp), "partner opened 1N: {}", deal[2]);
    }
    assert_eq!(deals, north.deals(&mut StdRng::seed_from_u64(3), 50));
    // Over one deal, the two stages are the first stage told that deal.
    let mut rng = StdRng::seed_from_u64(5);
    let model = TricksModel { form: Form::Gaussian, shape: Shape::Exact(Count::Hcp, Extras::ALL), params: (0..Form::Gaussian.size(Shape::Exact(Count::Hcp, Extras::ALL))).map(|_| rng.gen_range(-0.1..0.1)).collect() };
    let exact = Knowledge::exact(north.hand, deals[0][2]);
    assert_eq!(model.chances(&exact, Some(Suit::Spades), Declarer::Me), model.chances_over(&deals[..1], Some(Suit::Spades), Declarer::Me));
}

/// What [`score_two_stage_tricks`] keeps of a question: its kind, its
/// weight with all weighed alike and with the suits where no fit is known
/// weighed 0.05, the log of the chance of the tricks taken by each of
/// [`MODELS`] (`None` for one not scored at the moment), and for a game of
/// the seat's side, whether it made and each model's chance of making it.
struct Scored {
    kind: usize,
    weights: [f64; 2],
    logs: [Option<f64>; 4],
    game: Option<(bool, [Option<f64>; 4])>,
}

/// The models that [`score_two_stage_tricks`] scores: a direct model, the
/// two stages over hands that fit the bounds and over those that come
/// closest to being bid as the auction was, and the first stage told
/// partner's real hand, which is as well as the second stage could do.
const MODELS: [&str; 4] = ["direct", "bounds", "replayed", "real hand"];

/// What partner has done by a moment, for the diagnostic of the second
/// stage.
const PARTNER_DID: [&str; 4] = ["opened", "only passed", "made another call", "not called yet"];

/// Where partner's real value of something falls among the values of the
/// dealt hands of partner: their mean and variance, the real value, and the
/// randomized probability integral transform, the share of dealt values
/// below the real one and a random part of the share equal to it, which is
/// uniform between 0 and 1 when the real hands are drawn as the dealt ones
/// are.
struct Placed {
    dealt: f64,
    variance: f64,
    real: f64,
    pit: f64,
}

/// [`Placed`] for the `dealt` values, the `real` one and a uniform `u`.
fn placed(dealt: &[u8], real: u8, u: f64) -> Placed {
    let n = dealt.len() as f64;
    let below = dealt.iter().filter(|&&x| x < real).count() as f64;
    let equal = dealt.iter().filter(|&&x| x == real).count() as f64;
    let mean = dealt.iter().map(|&x| f64::from(x)).sum::<f64>() / n;
    let variance = dealt.iter().map(|&x| (f64::from(x) - mean).powi(2)).sum::<f64>() / n;
    Placed { dealt: mean, variance, real: f64::from(real), pit: (below + u * equal) / n }
}

/// How the dealt hands of partner of a moment place partner's real hand:
/// its high-card points, its length in each suit, and the share of the
/// deals that do not fit the calls.
struct Dealt {
    hcp: Placed,
    lengths: [Placed; 4],
    misfits: f64,
}

/// A moment of [`score_two_stage_tricks`]: its weight, its questions, what
/// partner has done (of [`PARTNER_DID`]), and how the hands dealt by the
/// bounds and those replayed place partner's real hand.
struct Moment {
    weight: f64,
    questions: Vec<Scored>,
    partner_did: usize,
    dealt: [Option<Dealt>; 2],
}

/// A line of [`score_two_stage_tricks`]'s diagnostic: how many, the mean
/// dealt and real values, the root mean square of the real less the dealt
/// mean beside the root of the mean dealt variance (the two are the same
/// when the real hands are drawn as the dealt ones are), how often the
/// transform falls in the central 50% and 90%, and its histogram in tenths,
/// in percent; each of `placed` with its weight.
fn diagnostic(placed: &[(&Placed, f64)]) -> String {
    let n = placed.iter().map(|(_, w)| w).sum::<f64>().max(1e-300);
    let mean = |f: &dyn Fn(&Placed) -> f64| placed.iter().map(|(p, w)| w * f(p)).sum::<f64>() / n;
    let mut histogram = [0.0; 10];
    for (p, w) in placed {
        histogram[((p.pit * 10.0) as usize).min(9)] += w;
    }
    format!(
        "{:>6} {:>6.2} {:>6.2} {:>5.2} {:>5.2} {:>5.1}% {:>5.1}%  {}",
        placed.len(),
        mean(&|p| p.dealt),
        mean(&|p| p.real),
        mean(&|p| (p.real - p.dealt).powi(2)).sqrt(),
        mean(&|p| p.variance).sqrt(),
        100.0 * mean(&|p| f64::from(u8::from((0.25..0.75).contains(&p.pit)))),
        100.0 * mean(&|p| f64::from(u8::from((0.05..0.95).contains(&p.pit)))),
        histogram.map(|h| format!("{:>3.0}", 100.0 * h / n)).join(" ")
    )
}

/// Scores the model of tricks in two stages on the test moments of the
/// deals of `TRICKS_DATA` (comma-separated files of `bid-data`, at most
/// `TRICKS_DEALS` of them; seed 0 mod 5, a moment of each, as
/// [`fit_tricks_model`] chooses them), with the first stage the model of
/// [`Shape::Exact`] in `TRICKS_MODEL`.  At each moment it deals
/// `TRICKS_DEALT` (200) deals of the hands that the seat cannot see that
/// fit the calls ([`Knowledge::deals`], seeded by the deal's seed), and on
/// the first `TRICKS_REPLAYED` (5000) moments also keeps the `TRICKS_DEALT`
/// of [`OVERSAMPLE`] times as many deals that come closest to being bid as
/// the auction was by the robot's own system (as the opening lead's
/// ensemble does), which takes about a millisecond a deal.  Beside those it
/// scores the direct model in `TRICKS_DIRECT`, if given, and the first
/// stage told partner's real hand, on the same questions and weights.  It
/// reports the log-likelihood a question of each by the eight kinds of
/// question and overall, with every question weighed alike and with the
/// suits where the declaring side has no known fit weighed 0.05 (as
/// `TRICKS_NO_FIT=known:0.05`), on every moment and on the moments
/// replayed; how well each calibrates the chance of making game for the
/// seat's side; and, for the second stage alone, how the dealt hands of
/// partner place partner's real high-card points and lengths, by what
/// partner has done by the moment.  With `TRICKS_MOMENTS=every` (rather
/// than `deal`), each moment is weighed by how many its deal's auction has
/// to choose from, so that every moment of every auction counts alike, as
/// a robot meets them, and not each deal: one moment of each deal favours
/// the moments of short auctions, whose hands are weak.  On `PLAY_THREADS`
/// (6) threads.
#[test]
#[ignore = "deals hands for every test moment for minutes"]
fn score_two_stage_tricks() {
    let var = |name: &str, default: &str| std::env::var(name).unwrap_or_else(|_| default.to_string());
    let read = |path: &str| TricksModel::from_text(&std::fs::read_to_string(path).unwrap()).unwrap_or_else(|| panic!("{path} is not a model"));
    let model = read(&std::env::var("TRICKS_MODEL").expect("TRICKS_MODEL"));
    assert!(matches!(model.shape, Shape::Exact(..)), "TRICKS_MODEL is a first stage, of an exact shape");
    let direct = std::env::var("TRICKS_DIRECT").ok().map(|path| read(&path));
    let dealt: usize = var("TRICKS_DEALT", "200").parse().unwrap();
    let replayed: usize = var("TRICKS_REPLAYED", "5000").parse().unwrap();
    let deals: usize = var("TRICKS_DEALS", "1000000000").parse().unwrap();
    let threads: usize = var("PLAY_THREADS", "6").parse().unwrap();
    let every = match var("TRICKS_MOMENTS", "deal").as_str() {
        "deal" => false,
        "every" => true,
        other => panic!("TRICKS_MOMENTS is deal or every, not {other}"),
    };
    let pool = rayon::ThreadPoolBuilder::new().num_threads(threads).build().unwrap();
    let started = std::time::Instant::now();
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .take(deals)
        .collect();
    let points: Vec<Point> = pool.install(|| lines.par_iter().flat_map_iter(|line| points_of(line, 1, Partner::Shown)).filter(|p| p.seed % 5 == 0).collect());
    drop(lines);
    println!("{} test moments, the first {} replayed, {dealt} deals each, read in {:.0} s", points.len(), replayed.min(points.len()), started.elapsed().as_secs_f64());
    let done = std::sync::atomic::AtomicUsize::new(0);
    let moments: Vec<Moment> = pool.install(|| {
        points
            .par_iter()
            .enumerate()
            .map(|(j, point)| {
                let knowledge = &point.knowledge;
                let mut rng = StdRng::seed_from_u64(point.seed ^ 0x2_57a9e);
                let by_bounds = knowledge.deals(&mut rng, dealt);
                let by_replay = (j < replayed).then(|| {
                    let calls = [1, 2, 3].map(|k| (0..point.history.len()).filter(|&i| point.dealer + i == point.seat + k).collect::<Vec<_>>());
                    let replay = Replay::new(point.system.table(), &point.history, &calls, [Cards::EMPTY; 3]);
                    closest(knowledge.deals(&mut rng, dealt * OVERSAMPLE), dealt, |d| replay.calls_missed(&[d[1], d[2], d[3]]))
                });
                let real = Knowledge::exact(knowledge.hand, point.partner);
                let weight_of_moment = if every { point.moments as f64 } else { 1.0 };
                let mut questions = Vec::with_capacity(20);
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let tricks = point.tricks[declarer as usize][s] as usize;
                        let chances = [
                            direct.as_ref().map(|m| m.chances(knowledge, strain, declarer)),
                            Some(model.chances_over(&by_bounds, strain, declarer)),
                            by_replay.as_ref().map(|deals| model.chances_over(deals, strain, declarer)),
                            Some(model.chances(&real, strain, declarer)),
                        ];
                        let game = declarer.ours().then(|| {
                            let need = game_in(strain).level().unwrap() + 6;
                            (tricks >= need, chances.map(|c| c.map(|c| c[need..].iter().sum())))
                        });
                        questions.push(Scored {
                            kind: kind(strain, declarer),
                            weights: [1.0, f64::from(weight(knowledge, strain, declarer, Some((NoFit::Known, 0.05))))].map(|w| w * weight_of_moment),
                            logs: chances.map(|c| c.map(|c| c[tricks].max(1e-300).ln())),
                            game,
                        });
                    }
                }
                let partner_calls: Vec<Bid> = point.history.iter().enumerate().filter(|&(i, _)| point.dealer + i == point.seat + 2).map(|(_, &b)| b).collect();
                let partner_did = match () {
                    _ if partner_calls.is_empty() => 3,
                    _ if knowledge.opener == 1 => 0,
                    _ if partner_calls.iter().all(|&b| b == Bid::Pass) => 1,
                    _ => 2,
                };
                let mut place = |deals: &[[Cards; 4]]| {
                    let hcp: Vec<u8> = deals.iter().map(|d| d[2].values().hcp).collect();
                    Dealt {
                        hcp: placed(&hcp, point.partner.values().hcp, rng.gen()),
                        lengths: Suit::ALL.map(|suit| {
                            let lengths: Vec<u8> = deals.iter().map(|d| d[2].in_suit(suit).len() as u8).collect();
                            placed(&lengths, point.partner.in_suit(suit).len() as u8, rng.gen())
                        }),
                        misfits: deals.iter().filter(|d| !knowledge.fits(d)).count() as f64 / deals.len() as f64,
                    }
                };
                let dealt = [Some(place(&by_bounds)), by_replay.as_deref().map(&mut place)];
                let count = done.fetch_add(1, std::sync::atomic::Ordering::Relaxed) + 1;
                if count.is_multiple_of(5000) {
                    println!("    {count} moments in {:.0} s", started.elapsed().as_secs_f64());
                }
                Moment { weight: weight_of_moment, questions, partner_did, dealt }
            })
            .collect()
    });
    println!("scored in {:.0} s", started.elapsed().as_secs_f64());

    // The log-likelihood a question of each model, by kind and overall.
    let kinds = ["I declare, suit", "I declare, notrump", "partner, suit", "partner, notrump", "left, suit", "left, notrump", "right, suit", "right, notrump", "every kind"];
    let replayed_moments: Vec<&Moment> = moments.iter().take(replayed).collect();
    let all_moments: Vec<&Moment> = moments.iter().collect();
    for (title, chosen) in [("every test moment", &all_moments), ("the moments replayed", &replayed_moments)] {
        for (w, weighing) in ["every question weighed alike", "suits with no known fit weighed 0.05"].into_iter().enumerate() {
            println!("\nlog-likelihood a question, {title} ({}), {weighing}:", chosen.len());
            println!("{:>20} {:>9} {}", "kind", "questions", MODELS.map(|m| format!("{m:>10}")).join(" "));
            for (k, name) in kinds.iter().enumerate() {
                let questions: Vec<&Scored> = chosen.iter().flat_map(|m| &m.questions).filter(|q| k == KINDS || q.kind == k).collect();
                let columns = (0..MODELS.len()).map(|m| {
                    let (sum, total) = questions.iter().filter_map(|q| q.logs[m].map(|l| (q.weights[w] * l, q.weights[w]))).fold((0.0, 0.0), |(a, b), (x, y)| (a + x, b + y));
                    if total > 0.0 { format!("{:>10.4}", sum / total) } else { format!("{:>10}", "-") }
                });
                println!("{name:>20} {:>9} {}", questions.len(), columns.collect::<Vec<_>>().join(" "));
            }
        }
    }

    // How well each model calibrates the chance of making game, when the
    // seat's side declares.
    for (m, name) in MODELS.iter().enumerate() {
        let mut bins = [(0.0f64, 0.0f64, 0.0f64, 0usize); 10];
        for moment in &moments {
            for (made, chances) in moment.questions.iter().filter_map(|q| q.game) {
                let Some(p) = chances[m] else { continue };
                let (bin, w) = (((p * 10.0) as usize).min(9), moment.weight);
                bins[bin].0 += w * p;
                bins[bin].1 += w * f64::from(u8::from(made));
                bins[bin].2 += w;
                bins[bin].3 += 1;
            }
        }
        if bins.iter().all(|b| b.3 == 0) {
            continue;
        }
        println!("\nthe chance of making game by {name}, against how often it made, every game of the seat's side:");
        for (b, (p, made, w, n)) in bins.iter().enumerate().filter(|(_, b)| b.3 > 0) {
            println!("    {:.1}-{:.1}: {n:>9} games, predicted {:.3}, made {:.3}", b as f64 / 10.0, (b + 1) as f64 / 10.0, p / w, made / w);
        }
    }

    // The second stage alone: how the dealt hands of partner place partner's
    // real hand, by what partner has done.
    for (title, chosen, e) in [("fitting the bounds, every test moment", &all_moments, 0), ("fitting the bounds, the moments replayed", &replayed_moments, 0), ("replayed", &replayed_moments, 1)] {
        println!("\npartner's dealt hands {title}: moments, mean dealt, mean real, root mean square of real less dealt mean, root mean dealt variance, real in the central 50% and 90%, histogram of the transform in tenths (%); and the deals that do not fit the calls");
        for (what, of) in [("high-card points", 0), ("length in each suit", 1)] {
            println!("  {what}:");
            for (d, did) in PARTNER_DID.iter().chain(["at any moment"].iter()).enumerate() {
                let at: Vec<(&Dealt, f64)> = chosen.iter().filter(|m| d == PARTNER_DID.len() || m.partner_did == d).filter_map(|m| Some((m.dealt[e].as_ref()?, m.weight))).collect();
                let placed: Vec<(&Placed, f64)> = if of == 0 { at.iter().map(|&(d, w)| (&d.hcp, w)).collect() } else { at.iter().flat_map(|&(d, w)| d.lengths.iter().map(move |p| (p, w))).collect() };
                let misfits = at.iter().map(|(d, w)| w * d.misfits).sum::<f64>() / at.iter().map(|(_, w)| w).sum::<f64>().max(1e-300);
                println!("    {did:>18} {}  {:.2}% misfit", diagnostic(&placed), 100.0 * misfits);
            }
        }
    }
}

/// The mean of `xs` and its standard error.
fn mean_and_error(xs: &[f64]) -> (f64, f64) {
    let n = xs.len().max(1) as f64;
    let mean = xs.iter().sum::<f64>() / n;
    (mean, (xs.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / n / n).sqrt())
}

/// The chances when experts play still add up to one, and their mean is
/// lower by the chance of losing a trick, unless the declarer has no tricks.
#[test]
fn experts_lose_a_trick_by_chance() {
    let chances: [f64; 14] = std::array::from_fn(|k| if (8..=10).contains(&k) { 1.0 / 3.0 } else { 0.0 });
    let mean = |c: &[f64; 14]| c.iter().enumerate().map(|(k, p)| k as f64 * p).sum::<f64>();
    for (strain, loss) in [(None, NOTRUMP_EXPERT_LOSS), (Some(Suit::Spades), SUIT_EXPERT_LOSS)] {
        let experts = as_experts_play(chances, strain);
        assert!((experts.iter().sum::<f64>() - 1.0).abs() < 1e-12);
        assert!((mean(&chances) - mean(&experts) - loss).abs() < 1e-12);
    }
    let none: [f64; 14] = std::array::from_fn(|k| f64::from(u8::from(k == 0)));
    assert_eq!(as_experts_play(none, None), none);
}

/// Scores the second stage with the points formula as its first stage, on
/// the test moments of the deals of `TRICKS_DATA`, beside the first-stage
/// model in `TRICKS_MODEL` and the direct model in `TRICKS_DIRECT`: for every
/// declarer and strain, the chance of making each contract from the one
/// level to game, by its log loss and squared error, by whose side declares
/// and notrump or a suit.  Partner's hands are dealt `TRICKS_DEALT` (200)
/// times and replayed by the robot's system on the first `TRICKS_REPLAYED`
/// (10,000) moments, which are the ones scored, double dummy as the data
/// are; beside them, each first stage told partner's real hand, the best
/// that any second stage could do.  On `PLAY_THREADS` (6) threads.
#[test]
#[ignore = "deals hands for every test moment for minutes"]
fn score_two_stage_formula() {
    use crate::ai::points_formula::{chance_of_making, game_tricks, Counting, Play};
    let var = |name: &str, default: &str| std::env::var(name).unwrap_or_else(|_| default.to_string());
    let read = |path: &str| TricksModel::from_text(&std::fs::read_to_string(path).unwrap()).unwrap_or_else(|| panic!("{path} is not a model"));
    let model = read(&std::env::var("TRICKS_MODEL").expect("TRICKS_MODEL"));
    let direct = read(&std::env::var("TRICKS_DIRECT").expect("TRICKS_DIRECT"));
    let dealt: usize = var("TRICKS_DEALT", "200").parse().unwrap();
    let replayed: usize = var("TRICKS_REPLAYED", "10000").parse().unwrap();
    let threads: usize = var("PLAY_THREADS", "6").parse().unwrap();
    let pool = rayon::ThreadPoolBuilder::new().num_threads(threads).build().unwrap();
    let started = std::time::Instant::now();
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .collect();
    let points: Vec<Point> = pool.install(|| lines.par_iter().flat_map_iter(|line| points_of(line, 1, Partner::Shown)).filter(|p| p.seed % 5 == 0).collect());
    let points: Vec<Point> = points.into_iter().take(replayed).collect();
    drop(lines);
    const NAMES: [&str; 8] = ["direct", "stage one", "hcp", "decimal", "whole", "stage one, real", "decimal, real", "whole, real"];
    let countings = [Counting::Hcp, Counting::Decimal, Counting::Whole];
    // Sums of the log loss, the squared error and the count, by model and
    // group (our suit, our notrump, their suit, their notrump).
    let sums: Vec<[[f64; 3]; 4]> = pool.install(|| {
        points
            .par_iter()
            .map(|point| {
                let mut sums = [[[0.0; 3]; 4]; NAMES.len()];
                let knowledge = &point.knowledge;
                let mut rng = StdRng::seed_from_u64(point.seed ^ 0x2_57a9e);
                let calls = [1, 2, 3].map(|k| (0..point.history.len()).filter(|&i| point.dealer + i == point.seat + k).collect::<Vec<_>>());
                let replay = Replay::new(point.system.table(), &point.history, &calls, [Cards::EMPTY; 3]);
                let deals = closest(knowledge.deals(&mut rng, dealt * OVERSAMPLE), dealt, |d| replay.calls_missed(&[d[1], d[2], d[3]]));
                let partners: Vec<Knowledge> = deals.iter().map(|d| Knowledge::exact(knowledge.hand, d[2])).collect();
                let real = Knowledge::exact(knowledge.hand, point.partner);
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let taken = point.tricks[declarer as usize][s] as usize;
                        let group = 2 * usize::from(!declarer.ours()) + usize::from(strain.is_none());
                        let by_direct = direct.chances(knowledge, strain, declarer);
                        let by_stages = model.chances_over(&deals, strain, declarer);
                        let by_real = model.chances(&real, strain, declarer);
                        for tricks in 7..=game_tricks(strain) {
                            let formula = |counting, partner: &Knowledge| chance_of_making(counting, Play::DoubleDummy, partner, strain, declarer, tricks).unwrap();
                            let mean = |counting| partners.iter().map(|p| formula(counting, p)).sum::<f64>() / partners.len() as f64;
                            let chances = [
                                by_direct[tricks..].iter().sum(),
                                by_stages[tricks..].iter().sum(),
                                mean(countings[0]),
                                mean(countings[1]),
                                mean(countings[2]),
                                by_real[tricks..].iter().sum(),
                                formula(Counting::Decimal, &real),
                                formula(Counting::Whole, &real),
                            ];
                            let made = f64::from(u8::from(taken >= tricks));
                            for (m, &p) in chances.iter().enumerate() {
                                let p: f64 = p.clamp(1e-6, 1.0 - 1e-6);
                                let sum = &mut sums[m][group];
                                sum[0] -= made * p.ln() + (1.0 - made) * (1.0 - p).ln();
                                sum[1] += (p - made).powi(2);
                                sum[2] += 1.0;
                            }
                        }
                    }
                }
                sums.to_vec()
            })
            .reduce(
                || vec![[[0.0; 3]; 4]; NAMES.len()],
                |mut a, b| {
                    for (a, b) in a.iter_mut().zip(&b) {
                        for (a, b) in a.iter_mut().zip(b) {
                            for (a, b) in a.iter_mut().zip(b) {
                                *a += b;
                            }
                        }
                    }
                    a
                },
            )
    });
    println!("{} test moments, partner's hands dealt {dealt} times and replayed, in {:.0} s", points.len(), started.elapsed().as_secs_f64());
    println!("log loss (squared error) of the chance of making each contract from the one level to game, double dummy, a chance:");
    println!("{:>20} {}", "", NAMES.map(|n| format!("{n:>17}")).join(""));
    let groups = ["we declare a suit", "we declare NT", "they declare a suit", "they declare NT", "all"];
    for (g, name) in groups.iter().enumerate() {
        let cells: Vec<String> = sums
            .iter()
            .map(|by_group| {
                let s = if g == 4 { by_group.iter().fold([0.0; 3], |a, b| [a[0] + b[0], a[1] + b[1], a[2] + b[2]]) } else { by_group[g] };
                format!("{:>8.4} ({:.4})", s[0] / s[2], s[1] / s[2])
            })
            .collect();
        println!("{name:>20} {}", cells.join(" "));
    }
}
