//! The slam count of an optimal convention: what partner should tell in K
//! messages for the seat to decide on slam, and the chance of slam given the
//! seat's hand and the message (`robot/slam-model.md`).
//!
//! Partner, the sender, sees its own hand and sends one of K messages; the
//! seat, the receiver, sees its own hand and the message and chooses game, a
//! small slam or a grand slam.  The receiver's chances are probits with an
//! intercept for each message and a slope for each thing it counts of its
//! own hand, fitted on the other folds of the deals than the one it decides
//! on, and it decides by expected IMPs.  The sender's convention is
//! thresholds on one statistic of its hand, high-card points plus v of each
//! other thing it may tell, searched for the largest average gain over game,
//! J.  Nothing is aggregated: J is a plain average over the cases as the
//! deals hold them.
//!
//! The ignored tests are rungs of the plan's ladder of restrictions, and need
//! `PURE_DATA`, the deals solved from before the opening lead:
//! `PURE_DATA=target/slam-dd/dd-80k.jsonl cargo test -p robot --release notrump_points_convention -- --ignored --nocapture`.

use super::{density, normal};
use crate::ai::datagen::{records_in, Record, SEATS, STRAINS};
use crate::Seat;
use bridge_deck::{HandValuation, Suit};
use rayon::prelude::*;

/// What both partners know before slam is explored.
#[derive(Clone, Copy, Debug)]
struct Context {
    /// The fewest high-card points of each hand.
    min_hcp: u8,
    /// Whether both hands are balanced (4-3-3-3, 4-4-3-2 or 5-3-3-2).
    balanced: bool,
    /// The fewest trumps the two hands hold together, in a suit.
    min_fit: u8,
    vulnerable: bool,
}

impl Context {
    fn from_env() -> Context {
        let var = |name: &str| std::env::var(name).ok();
        Context {
            min_hcp: var("MIN_HCP").map_or(11, |n| n.parse().unwrap()),
            balanced: var("BALANCED").is_some_and(|b| b != "0"),
            min_fit: var("MIN_FIT").map_or(8, |n| n.parse().unwrap()),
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

/// The level of the game in a strain: 3NT, four of a major or five of a minor.
fn game(strain: Option<Suit>) -> usize {
    super::game_tricks(strain) - 6
}

/// What each contract (game, a small slam, a grand slam) gains over game,
/// in IMPs, when the declarer takes `tricks`.
fn gains(vulnerable: bool, strain: Option<Suit>, tricks: usize) -> [f64; 3] {
    let score = |level| super::inputs::score_by(vulnerable, level, strain, tricks);
    [game(strain), 6, 7].map(|level| f64::from(crate::ai::knowledge::imps(score(level) - score(game(strain)))))
}

/// What a player may count of a hand, or tell of it.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Feature {
    Points,
    Trumps,
}

impl Feature {
    fn of(self, hand: &HandValuation, trumps: Option<Suit>) -> f64 {
        match self {
            Feature::Points => f64::from(hand.hcp),
            Feature::Trumps => f64::from(trumps.map_or(0, |t| hand.length[t])),
        }
    }
}

/// One decision: the seat's hand, partner's, the strain, and what each
/// contract gains over game, in IMPs averaged over the two declarers.
#[derive(Clone)]
struct Case {
    fold: usize,
    /// The deal's seed, and the first of the side's seats (South or West).
    seed: u64,
    side: Seat,
    mine: HandValuation,
    partner: HandValuation,
    trumps: Option<Suit>,
    /// Whether each declarer takes 12 tricks, and 13, as 0, ½ or 1.
    makes: [f64; 2],
    gain: [f64; 3],
    /// What each contract gains with 11 or fewer tricks, 12 and 13, for the
    /// seat's decision.
    table: [[f64; 3]; 3],
    /// Everything that the ceiling may see of both hands ([`rich`]).
    rich: Vec<f64>,
    /// The chances of 12 and 13 tricks by today's count for slams, with
    /// partner's hand seen, and none when the quick losers forbid.
    today: [f64; 2],
    /// The tricks that the quick losers leave, with both hands seen.
    spare: usize,
    /// What a human-sized count may add up ([`HUMAN`]).
    human: Vec<f64>,
    /// The count for slams split by who can see it ([`split`]).
    split: Split,
    /// The parts that a count for slams may weigh, one by one ([`PARTS`]).
    parts: Vec<f64>,
}

/// The parts of a count for slams, each in points (or a count of suits, or a
/// flag), that [`Model::Parts`] weighs one by one.
const PARTS: [&str; 11] = [
    "high-card points of both hands",
    "partner's long points (lhcp less hcp)",
    "the seat's short points",
    "partner's trumps beyond three",
    "partner's singletons and voids (splinters)",
    "the seat's unprotected honours",
    "partner's unprotected honours",
    "side suits with neither an ace nor a void",
    "nine trumps",
    "ten or more trumps",
    "the seat's long points",
];

fn parts(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>) -> Vec<f64> {
    use super::Part;
    // Partner's short suits as a splinter would show them: those of one card or none.
    let a = super::amounts(mine, partner, partner, strain, true).map(f64::from);
    let fit = strain.map_or(0, |t| mine.length[t] + partner.length[t]);
    let flag = |x: bool| if x { 1.0 } else { 0.0 };
    vec![
        f64::from(mine.hcp) + f64::from(partner.hcp) - 28.0,
        f64::from(partner.lhcp) - f64::from(partner.hcp),
        a[Part::Short as usize] / 2.0,
        a[Part::PartnerTrumps as usize],
        a[Part::PartnerShort as usize] / 2.0,
        a[Part::Unprotected as usize],
        a[Part::PartnerUnprotected as usize],
        a[Part::Uncontrolled as usize],
        flag(fit == 9),
        flag(fit >= 10),
        f64::from(mine.lhcp) - f64::from(mine.hcp),
    ]
}

/// The count for slams split by who can see each part, for conventions in
/// which partner tells a range of its own part.
#[derive(Clone, Copy, Debug)]
struct Split {
    /// The seat's high-card points, short suits and unprotected honours.
    own: f64,
    /// Partner's high-card points, trumps beyond three, short suits and
    /// unprotected honours.
    partner: f64,
    /// The suits the count may take off that the seat does not control.
    own_uncontrolled: f64,
    /// The suits the count may take off that partner controls.
    partner_controls: f64,
    /// The suits the count takes off: neither hand controls them.
    uncontrolled: f64,
}

fn split(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>) -> Split {
    use super::Part;
    let (_, parts) = super::parts_by(&super::SLAM_WEIGHTS, mine, partner, partner, strain, true);
    let part = |p: Part| parts[p as usize];
    // At notrump a void stops nothing, as in the count.
    let controls = |hand: &HandValuation, suit: Suit| if strain.is_some() { hand.first_round_control[suit] > 0 } else { hand.ace_in_suit[suit] > 0 };
    let count = |f: &dyn Fn(Suit) -> bool| side_suits(strain).filter(|&s| f(s)).count() as f64;
    Split {
        own: f64::from(mine.hcp) + part(Part::Short) + part(Part::Unprotected),
        partner: f64::from(partner.hcp) + part(Part::PartnerTrumps) + part(Part::PartnerShort) + part(Part::PartnerUnprotected),
        own_uncontrolled: count(&|s| !controls(mine, s)),
        partner_controls: count(&|s| controls(partner, s)),
        uncontrolled: count(&|s| !controls(mine, s) && !controls(partner, s)),
    }
}

/// The parts that a human-sized count for slams may weigh, from both hands:
/// today's count for slams (centred on 28), the fit, and what the ceiling's
/// ranking found that today's count lacks.
const HUMAN: [&str; 6] = [
    "today's count for slams",
    "nine trumps",
    "ten or more trumps",
    "side suits with neither an ace nor a void",
    "side suits with neither a king, a singleton nor better",
    "two or more key cards missing",
];

fn human(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>) -> Vec<f64> {
    let fit = strain.map_or(0, |t| mine.length[t] + partner.length[t]);
    let flag = |x: bool| if x { 1.0 } else { 0.0 };
    let side = || side_suits(strain);
    let keys = strain.map_or(4 - (mine.aces + partner.aces).min(4), |t| 5 - (mine.keycards[t] + partner.keycards[t]).min(5));
    vec![
        super::slam_count(mine, partner, partner, strain, true) - 28.0,
        flag(fit == 9),
        flag(fit >= 10),
        side().filter(|&s| mine.first_round_control[s] + partner.first_round_control[s] == 0).count() as f64,
        side().filter(|&s| mine.second_round_control[s] + partner.second_round_control[s] == 0).count() as f64,
        flag(keys >= 2),
    ]
}

/// The folds by seed: the published deals are 0, 2, 3 and 4 mod 5.
const FOLDS: usize = 5;

/// The cases in notrump (`suits` false) or in each suit that the side has a
/// fit in.
fn cases(records: &[Record], context: Context, suits: bool) -> Vec<Case> {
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
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    match strain {
                        None if suits => continue,
                        Some(_) if !suits => continue,
                        Some(suit) if mine.length[suit] + theirs.length[suit] < context.min_fit => continue,
                        _ => {}
                    }
                    let tricks = [a[s] as usize, b[s] as usize];
                    let by = tricks.map(|t| gains(context.vulnerable, strain, t));
                    out.push(Case {
                        fold: (record.seed % FOLDS as u64) as usize,
                        seed: record.seed,
                        side: if matches!(me, Seat::South | Seat::North) { Seat::South } else { Seat::West },
                        mine,
                        partner: theirs,
                        trumps: strain,
                        makes: [12, 13].map(|need| tricks.iter().filter(|&&t| t >= need).count() as f64 / 2.0),
                        gain: [0, 1, 2].map(|c| (by[0][c] + by[1][c]) / 2.0),
                        table: [11, 12, 13].map(|t| gains(context.vulnerable, strain, t)),
                        rich: rich(&mine, &theirs, strain).into_iter().map(|(_, x)| x).collect(),
                        today: {
                            // As the lines are fitted: nothing shown of partner's short suits.
                            let count = super::slam_count(&mine, &theirs, &HandValuation::MAX, strain, true);
                            let fit = strain.map(|t| usize::from(mine.length[t] + theirs.length[t]));
                            let spare = 13 - super::fewest_quick_losers(&mine, &theirs, &theirs, strain).unwrap();
                            [12, 13].map(|tricks| if tricks > spare { 0.0 } else { super::slam_chance_at(super::Play::DoubleDummy, true, fit, tricks, count).unwrap() })
                        },
                        spare: 13 - super::fewest_quick_losers(&mine, &theirs, &theirs, strain).unwrap(),
                        human: human(&mine, &theirs, strain),
                        split: split(&mine, &theirs, strain),
                        parts: parts(&mine, &theirs, strain),
                    });
                }
            }
            out
        })
        .collect()
}

/// The receiver's model of its chances.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Model {
    /// An intercept for each message and a slope for each thing the seat counts.
    Common,
    /// No message: the seat sees the first `n` things partner could tell,
    /// each with a slope of its own.
    Sees(usize),
    /// No message: the seat sees the inputs of [`rich`] whose bits are set.
    Ceiling(u64),
    /// A box: an intercept for each range of partner's points, a slope for
    /// each thing the seat counts and for its own side controls, and slopes
    /// on what partner tells of its controls and key cards, put together
    /// with the seat's own hand ([`told_features`]).
    Boxes(Telling),
    /// No message: today's count for slams, with both hands seen.
    Today,
    /// No message: a probit in the parts of [`HUMAN`] whose bits are set,
    /// with no chance for a slam that the quick losers forbid if `gate`.
    Human(u64, bool),
    /// A range of partner's part of the count for slams ([`Split`]) and
    /// what partner tells of its controls: an intercept for each range, and
    /// slopes for the seat's own part, its trumps, and the controls, as the
    /// seat can count them.
    Counted(Controls),
    /// No message: a probit in the parts of [`PARTS`] whose bits are set,
    /// with no chance for a slam that the quick losers forbid.
    Parts(u64),
    /// No message: [`Case::parts`]' first, a count less 28, against fixed lines
    /// for 12 and 13 tricks, with fixed widths, and no chance for a slam
    /// that the quick losers forbid.
    Lines([f64; 2], [f64; 2]),
}

/// What partner tells of its controls, beside a range of its part of the
/// count, in [`Model::Counted`].
#[derive(Clone, Copy, Debug, PartialEq)]
enum Controls {
    /// Nothing: the seat counts the suits it does not control.
    Nothing,
    /// How many side suits it controls, which the seat counts beside its own.
    HowMany,
    /// Which side suits it controls: the seat counts those neither controls.
    Which,
}

impl Controls {
    fn patterns(self, suits: bool) -> usize {
        match (self, suits) {
            (Controls::Nothing, _) => 1,
            (Controls::HowMany, true) => 4,
            (Controls::HowMany, false) => 5,
            (Controls::Which, true) => 8,
            (Controls::Which, false) => 16,
        }
    }

    fn features(self, s: &Split) -> Vec<f64> {
        match self {
            Controls::Nothing => vec![s.own_uncontrolled],
            Controls::HowMany => vec![s.own_uncontrolled, s.partner_controls],
            Controls::Which => vec![s.uncontrolled],
        }
    }
}

/// What partner tells beside its points, in a box convention.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Telling {
    /// How many side suits it has first-round control of (ace or void).
    count: bool,
    /// Which side suits it has first-round control of.
    which: bool,
    /// Which side suits it has second-round control of (king or singleton, or better).
    second: bool,
    /// How many key cards it holds.
    keys: bool,
}

impl Telling {
    /// How many patterns partner's hand can tell, beside its points.
    fn patterns(self) -> usize {
        let suits = if self.second { 27 } else if self.which { 8 } else if self.count { 4 } else { 1 };
        suits * if self.keys { 6 } else { 1 }
    }

    fn name(self) -> String {
        let mut parts = vec!["points"];
        if self.count && !self.which {
            parts.push("how many side aces or voids");
        }
        if self.which {
            parts.push("which side suits have an ace or void");
        }
        if self.second {
            parts.push("which have a king or singleton");
        }
        if self.keys {
            parts.push("key cards");
        }
        parts.join(", ")
    }
}

/// The side suits, those that are not `trumps`.
fn side_suits(trumps: Option<Suit>) -> impl Iterator<Item = Suit> {
    Suit::ALL.into_iter().filter(move |&s| Some(s) != trumps)
}

/// What the seat counts of its own controls in a box convention: its side
/// suits with first-round control, and with second-round control.
fn own_controls(case: &Case) -> [f64; 2] {
    let hand = &case.mine;
    [
        side_suits(case.trumps).filter(|&s| hand.first_round_control[s] > 0).count() as f64,
        side_suits(case.trumps).filter(|&s| hand.second_round_control[s] > 0).count() as f64,
    ]
}

/// What the seat knows, from partner's telling and its own hand, of the
/// controls and key cards of the two hands together.
fn told_features(telling: Telling, case: &Case) -> Vec<f64> {
    let (a, b, trumps) = (&case.mine, &case.partner, case.trumps);
    let mut out = Vec::new();
    if telling.count {
        out.push(side_suits(trumps).filter(|&s| b.first_round_control[s] > 0).count() as f64);
    }
    if telling.which {
        out.push(side_suits(trumps).filter(|&s| a.first_round_control[s] + b.first_round_control[s] == 0).count() as f64);
    }
    if telling.second {
        out.push(side_suits(trumps).filter(|&s| a.second_round_control[s] + b.second_round_control[s] == 0).count() as f64);
    }
    if telling.keys {
        let missing = trumps.map_or(4 - (a.aces + b.aces).min(4), |t| 5 - (a.keycards[t] + b.keycards[t]).min(5));
        out.push(f64::from(u8::from(missing >= 1)));
        out.push(f64::from(u8::from(missing >= 2)));
    }
    out
}

/// The first `n` inputs of [`rich`], for [`Model::Ceiling`].
fn first(n: usize) -> u64 {
    if n >= 64 { u64::MAX } else { (1 << n) - 1 }
}

/// What one hand holds that may bear on slam, by name: its points and
/// trumps first, then the rest.  In notrump the side suits are all four.
fn hand_features(hand: &HandValuation, trumps: Option<Suit>) -> Vec<(&'static str, f64)> {
    let side = || Suit::ALL.into_iter().filter(move |&s| Some(s) != trumps);
    let sum = |f: &dyn Fn(Suit) -> u8| f64::from(side().map(f).sum::<u8>());
    let of_trumps = |f: &dyn Fn(Suit) -> u8| f64::from(trumps.map_or(0, f));
    vec![
        ("points", f64::from(hand.hcp)),
        ("trumps", of_trumps(&|t| hand.length[t])),
        ("length points", f64::from(hand.lhcp - hand.hcp)),
        ("shortness (3 void, 2 singleton, 1 doubleton)", sum(&|s| 3u8.saturating_sub(hand.length[s]))),
        ("king of trumps", of_trumps(&|t| hand.king_in_suit[t])),
        ("queen of trumps", of_trumps(&|t| hand.queen_in_suit[t])),
        ("aces", f64::from(hand.aces)),
        ("kings", f64::from(hand.kings)),
        ("side first-round controls", sum(&|s| hand.first_round_control[s])),
        ("side second-round controls", sum(&|s| hand.second_round_control[s])),
        ("unprotected honour points", f64::from(Suit::ALL.into_iter().map(|s| hand.unprotected_in_suit[s]).sum::<u8>())),
        ("longest side suit beyond 4", f64::from(side().map(|s| hand.length[s]).max().unwrap_or(0).saturating_sub(4))),
        ("losers (twice the new losing trick count)", f64::from(hand.nltc2)),
    ]
}

/// How many of [`hand_features`] each hand has.
const HAND: usize = 13;

/// What the two hands hold together that neither holds alone.
fn joint_features(a: &HandValuation, b: &HandValuation, trumps: Option<Suit>) -> Vec<(&'static str, f64)> {
    let side = || Suit::ALL.into_iter().filter(move |&s| Some(s) != trumps);
    let flag = |x: bool| if x { 1.0 } else { 0.0 };
    let keys = trumps.map_or(4 - (a.aces + b.aces).min(4), |t| 5 - (a.keycards[t] + b.keycards[t]).min(5));
    let uncontrolled = side().filter(|&s| a.first_round_control[s] + b.first_round_control[s] == 0).count();
    let unstopped = side().filter(|&s| a.second_round_control[s] + b.second_round_control[s] == 0).count();
    let wasted = |x: &HandValuation, y: &HandValuation| side().filter(|&s| y.length[s] <= 1).map(|s| x.hcp_in_suit[s]).sum::<u8>();
    let combined = f64::from(a.hcp + b.hcp) - 28.0;
    let longest = Suit::ALL.into_iter().filter(|&s| Some(s) != trumps).map(|s| a.length[s] + b.length[s]).max().unwrap();
    vec![
        ("key cards missing: one or more", flag(keys >= 1)),
        ("key cards missing: two or more", flag(keys >= 2)),
        ("side suits with no first-round control", uncontrolled as f64),
        ("side suits with no second-round control", unstopped as f64),
        ("a side suit with no second-round control", flag(unstopped >= 1)),
        ("honour points opposite shortness", f64::from(wasted(a, b) + wasted(b, a))),
        ("ten or more trumps", flag(trumps.is_some_and(|t| a.length[t] + b.length[t] >= 10))),
        ("longest side suit together beyond 7", f64::from(longest.saturating_sub(7))),
        ("combined points beyond 28, squared", combined * combined),
    ]
}

/// Everything the ceiling sees, in the order that its levels take it: both
/// hands' points and trumps, the rest of the seat's hand, the rest of
/// partner's, and what they hold together.
fn rich(mine: &HandValuation, partner: &HandValuation, trumps: Option<Suit>) -> Vec<(String, f64)> {
    let (a, b) = (hand_features(mine, trumps), hand_features(partner, trumps));
    let named = |who: &str, (name, x): &(&str, f64)| (format!("{who} {name}"), *x);
    let mut out: Vec<(String, f64)> = a[..2].iter().map(|f| named("my", f)).chain(b[..2].iter().map(|f| named("partner's", f))).collect();
    out.extend(a[2..].iter().map(|f| named("my", f)));
    out.extend(b[2..].iter().map(|f| named("partner's", f)));
    out.extend(joint_features(mine, partner, trumps).iter().map(|f| named("together:", f)));
    out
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
        let step = super::fit::solve(info, grad, n);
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

/// The receiver for one convention: probits for 12 and for 13 tricks.
struct Receiver {
    model: Model,
    k: usize,
    twelve: Vec<f64>,
    thirteen: Vec<f64>,
}

impl Receiver {
    fn new(problem: &Problem, model: Model, k: usize, cases: &[&Case], messages: &[usize]) -> Receiver {
        let n = problem.parameters(model, k);
        // A gated model is fitted only to the cases its gate lets through.
        let through = |case: &Case, which: usize| !matches!(model, Model::Human(_, true) | Model::Parts(_)) || case.spare >= 12 + which;
        let rows = |which: usize| -> Vec<(Vec<(usize, f64)>, f64)> {
            cases.iter().zip(messages).filter(|(case, _)| through(case, which)).map(|(case, &m)| (problem.design(model, k, case, m), case.makes[which])).collect()
        };
        if matches!(model, Model::Today | Model::Lines(..)) {
            return Receiver { model, k, twelve: vec![0.0], thirteen: vec![0.0] };
        }
        Receiver { model, k, twelve: fit(&rows(0), n), thirteen: fit(&rows(1), n) }
    }

    fn chances(&self, problem: &Problem, case: &Case, message: usize) -> (f64, f64) {
        match self.model {
            Model::Today => return (case.today[0], case.today[1].min(case.today[0])),
            Model::Lines(lines, widths) => {
                let chance = |t: usize| if case.spare < 12 + t { 0.0 } else { normal((case.parts[0] + 28.0 - lines[t]) / widths[t]) };
                return (chance(0), chance(1).min(chance(0)));
            }
            Model::Human(_, true) | Model::Parts(_) => {
                let (twelve, thirteen) = self.probit(problem, case, message);
                return (if case.spare < 12 { 0.0 } else { twelve }, if case.spare < 13 { 0.0 } else { thirteen });
            }
            _ => {}
        }
        self.probit(problem, case, message)
    }

    fn probit(&self, problem: &Problem, case: &Case, message: usize) -> (f64, f64) {
        let row = problem.design(self.model, self.k, case, message);
        let z = |w: &[f64]| row.iter().map(|&(i, v)| w[i] * v).sum::<f64>();
        let twelve = normal(z(&self.twelve));
        (twelve, normal(z(&self.thirteen)).min(twelve))
    }

    /// The contract with the largest expected gain: 0 game, 1 small slam, 2 grand.
    fn decide(&self, problem: &Problem, case: &Case, message: usize) -> usize {
        let (twelve, thirteen) = self.chances(problem, case, message);
        let chance = [1.0 - twelve, twelve - thirteen, thirteen];
        let value = |c: usize| (0..3).map(|t| chance[t] * case.table[t][c]).sum::<f64>();
        (0..3).max_by(|&a, &b| value(a).total_cmp(&value(b))).unwrap()
    }
}

/// The cases, what the seat counts of its own hand, and what partner may tell.
struct Problem {
    cases: Vec<Case>,
    own: Vec<Feature>,
    told: Vec<Feature>,
    /// The mean of each of `own` over the seats' hands, and of `told` over
    /// partners', so that the intercepts are moderate.
    centres: Vec<f64>,
    /// The mean of each of [`rich`].
    rich_centres: Vec<f64>,
    vulnerable: bool,
}

impl Problem {
    fn new(cases: Vec<Case>, own: Vec<Feature>, told: Vec<Feature>, vulnerable: bool) -> Problem {
        let n = cases.len() as f64;
        let mean = |f: &dyn Fn(&Case) -> f64| cases.iter().map(f).sum::<f64>() / n;
        let mut centres: Vec<f64> = own.iter().map(|f| mean(&|c: &Case| f.of(&c.mine, c.trumps))).collect();
        centres.extend(told.iter().map(|f| mean(&|c: &Case| f.of(&c.partner, c.trumps))));
        let width = cases.first().map_or(0, |c| c.rich.len());
        let rich_centres = (0..width).map(|j| mean(&|c: &Case| c.rich[j])).collect();
        Problem { cases, own, told, centres, rich_centres, vulnerable }
    }

    fn parameters(&self, model: Model, k: usize) -> usize {
        match model {
            Model::Common => k + self.own.len(),
            Model::Boxes(telling) => k + self.own.len() + 2 + usize::from(telling.count) + usize::from(telling.which) + usize::from(telling.second) + 2 * usize::from(telling.keys),
            Model::Sees(n) => 1 + self.own.len() + n,
            Model::Ceiling(set) => 1 + (set & first(self.rich_centres.len())).count_ones() as usize,
            Model::Today | Model::Lines(..) => 1,
            Model::Human(set, _) => 1 + (set & first(HUMAN.len())).count_ones() as usize,
            Model::Parts(set) => 1 + set.count_ones() as usize,
            Model::Counted(controls) => k + 1 + self.own.len() + controls.features(&self.cases[0].split).len(),
        }
    }

    /// The probit's inputs for a case that receives `message`, as (index, value).
    fn design(&self, model: Model, k: usize, case: &Case, message: usize) -> Vec<(usize, f64)> {
        let own = self.own.iter().enumerate().map(|(j, f)| f.of(&case.mine, case.trumps) - self.centres[j]);
        match model {
            Model::Common => std::iter::once((message, 1.0)).chain(own.enumerate().map(|(j, x)| (k + j, x))).collect(),
            Model::Boxes(telling) => std::iter::once((message, 1.0))
                .chain(own.chain(own_controls(case)).chain(told_features(telling, case)).enumerate().map(|(j, x)| (k + j, x)))
                .collect(),
            Model::Today | Model::Lines(..) => vec![(0, 0.0)],
            Model::Counted(controls) => std::iter::once((message, 1.0))
                .chain(std::iter::once(case.split.own - 16.0).chain(own).chain(controls.features(&case.split)).enumerate().map(|(j, x)| (k + j, x)))
                .collect(),
            Model::Parts(set) => std::iter::once((0, 1.0))
                .chain((0..case.parts.len()).filter(|j| set >> j & 1 == 1).enumerate().map(|(p, j)| (1 + p, case.parts[j])))
                .collect(),
            Model::Human(set, _) => std::iter::once((0, 1.0))
                .chain((0..HUMAN.len()).filter(|j| set >> j & 1 == 1).enumerate().map(|(p, j)| (1 + p, case.human[j])))
                .collect(),
            Model::Ceiling(set) => std::iter::once((0, 1.0))
                .chain((0..self.rich_centres.len()).filter(|j| set >> j & 1 == 1).enumerate().map(|(p, j)| (1 + p, case.rich[j] - self.rich_centres[j])))
                .collect(),
            Model::Sees(n) => {
                let o = self.own.len();
                let told = self.told[..n].iter().enumerate().map(|(j, f)| (1 + o + j, f.of(&case.partner, case.trumps) - self.centres[o + j]));
                std::iter::once((0, 1.0)).chain(own.enumerate().map(|(j, x)| (1 + j, x))).chain(told).collect()
            }
        }
    }

    /// J, the gain over game in IMPs per case, out of fold: each fold's
    /// cases are decided by a receiver fitted on the others.
    fn value(&self, model: Model, k: usize, messages: &[usize]) -> f64 {
        let chosen = self.choices(model, k, messages);
        self.cases.iter().zip(chosen).map(|(case, c)| case.gain[c]).sum::<f64>() / self.cases.len() as f64
    }

    /// The contract that the seat chooses in each case, by a receiver fitted
    /// on the other folds.
    fn choices(&self, model: Model, k: usize, messages: &[usize]) -> Vec<usize> {
        let mut chosen = vec![0; self.cases.len()];
        let by_fold: Vec<Vec<(usize, usize)>> = (0..FOLDS)
            .into_par_iter()
            .map(|fold| {
                let train: Vec<(&Case, usize)> = self.cases.iter().zip(messages).filter(|(case, _)| case.fold != fold).map(|(c, &m)| (c, m)).collect();
                let test: Vec<usize> = (0..self.cases.len()).filter(|&i| self.cases[i].fold == fold).collect();
                if test.is_empty() {
                    return Vec::new();
                }
                let (cases, sent): (Vec<&Case>, Vec<usize>) = train.into_iter().unzip();
                let receiver = Receiver::new(self, model, k, &cases, &sent);
                test.into_iter().map(|i| (i, receiver.decide(self, &self.cases[i], messages[i]))).collect()
            })
            .collect();
        for (i, c) in by_fold.into_iter().flatten() {
            chosen[i] = c;
        }
        chosen
    }

    /// Partner's statistic: high-card points plus `v` of each other thing it may tell.
    fn statistic(&self, v: &[f64], case: &Case) -> f64 {
        self.told.iter().zip(v).map(|(f, v)| v * f.of(&case.partner, case.trumps)).sum()
    }

    /// The best thresholds on the statistic with weights `v`, for `k`
    /// messages, by coordinates from quantiles of the statistic and from
    /// quantiles of its upper half.
    fn convention(&self, v: &[f64], k: usize) -> (Vec<f64>, f64) {
        self.convention_by(Model::Common, v, k)
    }

    /// [`Problem::convention`], with the receiver's `model`.
    fn convention_by(&self, model: Model, v: &[f64], k: usize) -> (Vec<f64>, f64) {
        self.convention_on(model, self.cases.iter().map(|c| self.statistic(v, c)).collect(), k)
    }

    /// The best thresholds on partner's statistic `stats`, one for each case,
    /// for `k` messages, with the receiver's `model`.
    fn convention_on(&self, model: Model, stats: Vec<f64>, k: usize) -> (Vec<f64>, f64) {
        let messages = |thresholds: &[f64]| -> Vec<usize> { stats.iter().map(|&s| thresholds.iter().filter(|&&t| s >= t).count()).collect() };
        if k == 1 {
            return (Vec::new(), self.value(model, 1, &messages(&[])));
        }
        let mut sorted = stats.clone();
        sorted.sort_by(f64::total_cmp);
        let mut candidates = sorted.clone();
        candidates.dedup();
        candidates.remove(0);
        let at = |indices: &[usize]| -> Vec<f64> { indices.iter().map(|&i| candidates[i]).collect() };
        let evaluate = |indices: &[usize]| self.value(model, k, &messages(&at(indices)));
        let starts = [0.0, 0.5].map(|from: f64| {
            let mut indices: Vec<usize> = (1..k)
                .map(|i| {
                    let q = sorted[((from + (1.0 - from) * i as f64 / k as f64) * (sorted.len() - 1) as f64) as usize];
                    candidates.partition_point(|&c| c < q)
                })
                .collect();
            for i in 1..indices.len() {
                indices[i] = indices[i].max(indices[i - 1] + 1);
            }
            indices
        });
        let mut best: Option<(Vec<usize>, f64)> = None;
        for start in starts {
            if start.last().is_some_and(|&l| l >= candidates.len()) {
                continue;
            }
            let mut indices = start;
            let mut value = evaluate(&indices);
            loop {
                let mut moved = false;
                for i in 0..indices.len() {
                    let low = if i == 0 { 0 } else { indices[i - 1] + 1 };
                    let high = if i + 1 == indices.len() { candidates.len() - 1 } else { indices[i + 1] - 1 };
                    let (t, v) = (low..=high)
                        .into_par_iter()
                        .map(|t| {
                            let mut trial = indices.clone();
                            trial[i] = t;
                            (t, evaluate(&trial))
                        })
                        .max_by(|a, b| a.1.total_cmp(&b.1))
                        .unwrap();
                    if v > value + 1e-12 && t != indices[i] {
                        indices[i] = t;
                        value = v;
                        moved = true;
                    }
                }
                if !moved {
                    break;
                }
            }
            if best.as_ref().is_none_or(|b| value > b.1) {
                best = Some((indices, value));
            }
        }
        let (indices, value) = best.unwrap();
        (at(&indices), value)
    }

    fn messages(&self, v: &[f64], thresholds: &[f64]) -> Vec<usize> {
        self.cases.iter().map(|c| thresholds.iter().filter(|&&t| self.statistic(v, c) >= t).count()).collect()
    }
}

fn problem(suits: bool, own: Vec<Feature>, told: Vec<Feature>) -> Problem {
    let records = records_in(&std::env::var("PURE_DATA").expect("PURE_DATA names the deals, as in target/slam-dd/dd-80k.jsonl"));
    let context = Context::from_env();
    println!("ROW context {context:?}, {} deals", records.len());
    Problem::new(cases(&records, context, suits), own, told, context.vulnerable)
}

fn mean_of(cases: &[&Case], f: impl Fn(&Case) -> f64) -> f64 {
    cases.iter().map(|c| f(c)).sum::<f64>() / cases.len() as f64
}

fn best_gain(case: &Case) -> f64 {
    case.gain.iter().cloned().fold(f64::MIN, f64::max)
}

/// The cases by combined points and by fit, the bounds, and the best
/// convention for each number of messages.
fn run(problem: &Problem, ks: &[usize]) {
    let cases: Vec<&Case> = problem.cases.iter().collect();
    println!("ROW {} cases; 12 tricks {:.4}, 13 tricks {:.4}", cases.len(), mean_of(&cases, |c| c.makes[0]), mean_of(&cases, |c| c.makes[1]));
    for total in 22..=40u8 {
        let these: Vec<&Case> = cases.iter().copied().filter(|c| c.mine.hcp + c.partner.hcp == total).collect();
        if !these.is_empty() {
            println!(
                "ROW combined {total}: {:6} cases, 12 tricks {:.3}, 13 tricks {:.3}, best gain {:+.2}",
                these.len(),
                mean_of(&these, |c| c.makes[0]),
                mean_of(&these, |c| c.makes[1]),
                mean_of(&these, best_gain)
            );
        }
    }
    if cases[0].trumps.is_some() {
        for fit in 8..=11u8 {
            let these: Vec<&Case> =
                cases.iter().copied().filter(|c| c.trumps.is_some_and(|t| (c.mine.length[t] + c.partner.length[t]).min(11) == fit)).collect();
            if !these.is_empty() {
                println!(
                    "ROW fit {fit}{}: {:6} cases, combined points {:.2}, 12 tricks {:.3}, 13 tricks {:.3}",
                    if fit == 11 { "+" } else { "" },
                    these.len(),
                    mean_of(&these, |c| f64::from(c.mine.hcp + c.partner.hcp)),
                    mean_of(&these, |c| c.makes[0]),
                    mean_of(&these, |c| c.makes[1])
                );
            }
        }
    }
    let zeros = vec![0; cases.len()];
    let sees: Vec<String> =
        (1..=problem.told.len()).map(|n| format!("sees partner's {:?} {:+.4}", &problem.told[..n], problem.value(Model::Sees(n), 1, &zeros))).collect();
    println!("ROW bounds: best contract {:+.4}, {}", mean_of(&cases, best_gain), sees.join(", "));
    for &k in ks {
        let weights: Vec<Vec<f64>> = if problem.told.len() == 1 { vec![vec![1.0]] } else { (0..=8).map(|i| vec![1.0, f64::from(i) / 2.0]).collect() };
        let mut tried: Vec<(Vec<f64>, Vec<f64>, f64)> = weights.into_iter().map(|v| { let (t, j) = problem.convention(&v, k); (v, t, j) }).collect();
        if problem.told.len() == 2 && k > 1 {
            let best = tried.iter().max_by(|a, b| a.2.total_cmp(&b.2)).unwrap().0[1];
            for v in [best - 0.25, best + 0.25] {
                if v >= 0.0 {
                    let (t, j) = problem.convention(&[1.0, v], k);
                    tried.push((vec![1.0, v], t, j));
                }
            }
            let line: Vec<String> = tried.iter().map(|(v, _, j)| format!("{}: {j:+.4}", v[1])).collect();
            println!("ROW K {k:2}: J by v, {}", line.join(", "));
        }
        let (v, thresholds, value) = tried.into_iter().max_by(|a, b| a.2.total_cmp(&b.2)).unwrap();
        let shown: Vec<String> = thresholds.iter().map(|t| format!("{t}")).collect();
        println!("ROW K {k:2}: J {value:+.4} IMPs a case, v {v:?}, statistic from [{}]", shown.join(", "));
        report(problem, &v, &thresholds);
    }
}

/// The receiver of a convention fitted on all the cases: what each message
/// adds to the seat's points, what the seat's other counts are worth in
/// points, and the seat's points at which it bids slam.
fn report(problem: &Problem, v: &[f64], thresholds: &[f64]) {
    let k = thresholds.len() + 1;
    let messages = problem.messages(v, thresholds);
    let all: Vec<&Case> = problem.cases.iter().collect();
    let receiver = Receiver::new(problem, Model::Common, k, &all, &messages);
    let (slope, slope13) = (receiver.twelve[k], receiver.thirteen[k]);
    let trumps = problem.cases[0].trumps.map(|_| Suit::Spades);
    let lengths: Vec<u8> = if problem.own.contains(&Feature::Trumps) { vec![3, 4, 5] } else { vec![0] };
    for message in 0..k {
        let these: Vec<&Case> = problem.cases.iter().zip(&messages).filter(|(_, &m)| m == message).map(|(c, _)| c).collect();
        let means: Vec<String> =
            problem.told.iter().map(|f| format!("{:?} {:.2}", f, mean_of(&these, |c| f.of(&c.partner, c.trumps)))).collect();
        let mut by_length = Vec::new();
        for &n in &lengths {
            let mut starts = Vec::new();
            let mut last = 0;
            for mine in 0..=40u8 {
                let mut hand = HandValuation::MIN;
                hand.hcp = mine;
                if let Some(t) = trumps {
                    hand.length[t] = n;
                }
                let case = Case {
                    fold: 0,
                    seed: 0,
                    side: Seat::South,
                    mine: hand,
                    partner: hand,
                    trumps,
                    makes: [0.0; 2],
                    gain: [0.0; 3],
                    table: [11, 12, 13].map(|t| gains(problem.vulnerable, trumps, t)),
                    rich: Vec::new(),
                    today: [0.0; 2],
                    spare: 13,
                    human: Vec::new(),
                    split: split(&hand, &hand, trumps),
                    parts: Vec::new(),
                };
                let choice = receiver.decide(problem, &case, message);
                if choice != last {
                    starts.push(format!("{} from {mine}", ["game", "6", "7"][choice]));
                    last = choice;
                }
            }
            by_length.push(if trumps.is_some() { format!("{n} trumps: {}", starts.join(", ")) } else { starts.join(", ") });
        }
        println!(
            "ROW   message {message}: {} cases, partner's {}; adds {:+.2} points (13 tricks {:+.2}); {}",
            these.len(),
            means.join(", "),
            receiver.twelve[message] / slope,
            receiver.thirteen[message] / slope13,
            by_length.join("; ")
        );
    }
    let worth: Vec<String> = problem
        .own
        .iter()
        .enumerate()
        .skip(1)
        .map(|(j, f)| format!("{f:?} {:+.2} ({:+.2})", receiver.twelve[k + j] / slope, receiver.thirteen[k + j] / slope13))
        .collect();
    println!("ROW   slopes on the seat's points: 12 tricks {slope:.3}, 13 tricks {slope13:.3}; in points (12; 13): {}", worth.join(", "));
}

/// Notrump, partner tells only its high-card points, and the seat counts
/// only its own.
#[test]
#[ignore = "needs PURE_DATA"]
fn notrump_points_convention() {
    let problem = problem(false, vec![Feature::Points], vec![Feature::Points]);
    run(&problem, &[1, 2, 3, 4, 6, 8, 12]);
}

/// A suit that the side has a fit in: partner tells its high-card points and
/// its length in trumps as one statistic, and the seat counts both of its own.
#[test]
#[ignore = "needs PURE_DATA"]
fn suit_points_and_trumps_convention() {
    let problem = problem(true, vec![Feature::Points, Feature::Trumps], vec![Feature::Points, Feature::Trumps]);
    run(&problem, &[1, 2, 3, 4, 6, 8]);
}

/// The ceiling: J for a seat that sees both hands, by levels: both hands'
/// points and trumps; with the rest of its own hand; with the rest of
/// partner's; with what they hold together.  Then the weights of the last,
/// fitted on all the cases, in points.
fn ceiling(problem: &Problem) {
    let cases: Vec<&Case> = problem.cases.iter().collect();
    let width = problem.rich_centres.len();
    let zeros = vec![0; cases.len()];
    println!("ROW {} cases; best contract {:+.4}", cases.len(), mean_of(&cases, best_gain));
    for (name, n) in [
        ("points and trumps of both hands", 4),
        ("and the rest of my hand", 4 + HAND - 2),
        ("and the rest of partner's", 4 + 2 * (HAND - 2)),
        ("and what they hold together", width),
    ] {
        println!("ROW ceiling, {name} ({n} inputs): J {:+.4}", problem.value(Model::Ceiling(first(n)), 1, &zeros));
    }
    let receiver = Receiver::new(problem, Model::Ceiling(first(width)), 1, &cases, &zeros);
    let names = rich(&cases[0].mine, &cases[0].partner, cases[0].trumps);
    let (slope, slope13) = (receiver.twelve[1], receiver.thirteen[1]);
    println!("ROW slope on my points: 12 tricks {slope:.3}, 13 tricks {slope13:.3}; each input in my points (12 tricks, 13 tricks), and its spread:");
    for (j, (name, _)) in names.iter().enumerate() {
        let spread = (mean_of(&cases, |c| (c.rich[j] - problem.rich_centres[j]).powi(2))).sqrt();
        println!("ROW   {name:55} {:+6.2} {:+6.2}   sd {spread:.2}", receiver.twelve[1 + j] / slope, receiver.thirteen[1 + j] / slope13);
    }
}

/// The ceiling in a suit that the side has a fit in.
#[test]
#[ignore = "needs PURE_DATA"]
fn suit_ceiling() {
    ceiling(&problem(true, vec![Feature::Points], vec![Feature::Points]));
}

/// The ceiling in notrump.
#[test]
#[ignore = "needs PURE_DATA"]
fn notrump_ceiling() {
    ceiling(&problem(false, vec![Feature::Points], vec![Feature::Points]));
}

/// The tricks of each redeal of the opponents' cards, by the deal's seed,
/// the side's first seat and the strain (as `STRAINS` numbers them): for
/// each redeal, the tricks of the side's two declarers.
type Redeals = std::collections::HashMap<(u64, usize, usize), Vec<[usize; 2]>>;

/// The redeals that `slam-redeal` wrote to the file `REDEAL_DATA`.
fn redeals() -> Redeals {
    let path = std::env::var("REDEAL_DATA").expect("REDEAL_DATA names the output of slam-redeal");
    let mut out = Redeals::new();
    for line in std::fs::read_to_string(&path).expect("cannot read REDEAL_DATA").lines().filter(|l| !l.trim().is_empty()) {
        let Ok(v) = serde_json::from_str::<serde_json::Value>(line) else { continue };
        let seed = v["seed"].as_u64().unwrap();
        let side = crate::ai::datagen::parse_seat(v["declarers"][0].as_str().unwrap()).unwrap();
        let strains: Vec<usize> = v["strains"].as_array().unwrap().iter().map(|s| s.as_u64().unwrap() as usize).collect();
        let tricks = v["tricks"].as_array().unwrap();
        for (k, &s) in strains.iter().enumerate() {
            let by: Vec<[usize; 2]> = tricks
                .iter()
                .map(|redeal| {
                    let pair = &redeal[k];
                    [pair[0].as_u64().unwrap() as usize, pair[1].as_u64().unwrap() as usize]
                })
                .collect();
            out.insert((seed, side as usize, s), by);
        }
    }
    out
}

/// The true ceiling: the seat that knows the chance of each number of tricks
/// given both of the side's hands, from the redeals, against the probit
/// ceilings and the best contract on the same cases.  The redeals cover a
/// sample of the sides whose hands have 25 or more points together; the
/// estimate for every case counts the cases below that as game.
fn true_ceiling(problem: &Problem, redeals: &Redeals) {
    let strain_index = |t: Option<Suit>| STRAINS.iter().position(|&s| s == t).unwrap();
    let solved: Vec<(usize, &Vec<[usize; 2]>)> = problem
        .cases
        .iter()
        .enumerate()
        .filter_map(|(i, c)| redeals.get(&(c.seed, c.side as usize, strain_index(c.trumps))).map(|r| (i, r)))
        .collect();
    let eligible = problem.cases.iter().filter(|c| c.mine.hcp + c.partner.hcp >= 25).count();
    let n = problem.cases.len() as f64;
    let m = solved.len() as f64;
    let scale = eligible as f64 / m;
    println!("ROW {} cases, {eligible} with 25 points or more together, {} of them solved again ({} redeals each)", problem.cases.len(), solved.len(), solved.first().map_or(0, |s| s.1.len()));
    let in_sample = |gain: &dyn Fn(usize) -> f64| solved.iter().map(|&(i, _)| gain(i)).sum::<f64>() / m;
    let whole = |gain: &dyn Fn(usize) -> f64| {
        let below: f64 = (0..problem.cases.len()).filter(|&i| problem.cases[i].mine.hcp + problem.cases[i].partner.hcp < 25).map(gain).sum();
        (below + scale * solved.iter().map(|&(i, _)| gain(i)).sum::<f64>()) / n
    };
    let row = |name: &str, gain: &dyn Fn(usize) -> f64| println!("ROW {name:55} {:+.4} on the solved cases, {:+.4} for every case", in_sample(gain), whole(gain));
    let best = |i: usize| best_gain(&problem.cases[i]);
    row("best contract", &best);
    // The true chance: what each contract gains on average over the redeals.
    let expected: std::collections::HashMap<usize, [f64; 3]> = solved
        .iter()
        .map(|&(i, r)| {
            let case = &problem.cases[i];
            let mut sum = [0.0; 3];
            for pair in r {
                for &t in pair {
                    let g = gains(problem.vulnerable, case.trumps, t);
                    (0..3).for_each(|c| sum[c] += g[c]);
                }
            }
            (i, sum.map(|x| x / (2 * r.len()) as f64))
        })
        .collect();
    let truth = |i: usize| {
        expected.get(&i).map_or(0.0, |e| {
            let c = (0..3).max_by(|&a, &b| e[a].total_cmp(&e[b])).unwrap();
            problem.cases[i].gain[c]
        })
    };
    row("the true chance given both hands, on the deal", &truth);
    row("the true chance given both hands, on average", &|i: usize| expected.get(&i).map_or(0.0, |e| e.iter().cloned().fold(f64::MIN, f64::max)));
    let zeros = vec![0; problem.cases.len()];
    let width = problem.rich_centres.len();
    for (name, model) in [
        ("today's count for slams, seeing both hands", Model::Today),
        ("probit: both hands' points and trumps", Model::Ceiling(first(4))),
        ("probit: everything, both hands and together", Model::Ceiling(first(width))),
    ] {
        let chosen = problem.choices(model, 1, &zeros);
        row(name, &|i: usize| problem.cases[i].gain[chosen[i]]);
    }
}

/// The true ceiling in a suit that the side has a fit in, and in notrump.
#[test]
#[ignore = "needs PURE_DATA and REDEAL_DATA"]
fn true_ceilings() {
    let redeals = redeals();
    for suits in [true, false] {
        println!("ROW {}", if suits { "suits" } else { "notrump" });
        true_ceiling(&problem(suits, vec![Feature::Points], vec![Feature::Points]), &redeals);
    }
}

/// Adds the inputs of [`rich`] to both hands' points and trumps one at a
/// time, each time the one that raises J most, out of fold, and prints what
/// each candidate would have added.  `ROUNDS` limits the rounds (12).
fn rank(problem: &Problem) {
    let zeros = vec![0; problem.cases.len()];
    let names: Vec<String> = rich(&problem.cases[0].mine, &problem.cases[0].partner, problem.cases[0].trumps).into_iter().map(|(n, _)| n).collect();
    let rounds: usize = std::env::var("ROUNDS").map_or(12, |n| n.parse().unwrap());
    // Inputs that never vary (trumps in notrump) are left out.
    let varies = |j: usize| problem.cases.iter().any(|c| (c.rich[j] - problem.rich_centres[j]).abs() > 1e-9);
    let mut set = first(4);
    let mut value = problem.value(Model::Ceiling(set), 1, &zeros);
    println!("ROW start, both hands' points and trumps: J {value:+.4}; everything: {:+.4}", problem.value(Model::Ceiling(first(names.len())), 1, &zeros));
    for round in 1..=rounds {
        let mut tries: Vec<(usize, f64)> = (0..names.len())
            .filter(|&j| set >> j & 1 == 0 && varies(j))
            .map(|j| (j, problem.value(Model::Ceiling(set | 1 << j), 1, &zeros)))
            .collect();
        if tries.is_empty() {
            break;
        }
        tries.sort_by(|a, b| b.1.total_cmp(&a.1));
        let (j, best) = tries[0];
        println!("ROW round {round}: add {} -> J {best:+.4} ({:+.4})", names[j], best - value);
        for (k, v) in tries.iter().skip(1).take(6) {
            println!("ROW            then {:55} {:+.4}", names[*k], v - value);
        }
        set |= 1 << j;
        value = best;
    }
}

/// [`rank`] in a suit that the side has a fit in, and in notrump.
#[test]
#[ignore = "needs PURE_DATA"]
fn rank_features() {
    for suits in [true, false] {
        println!("ROW {}", if suits { "suits" } else { "notrump" });
        rank(&problem(suits, vec![Feature::Points], vec![Feature::Points]));
    }
}

/// Box conventions in a suit that the side has a fit in: partner tells a
/// range of its points plus trumps, and with it some of its controls and key
/// cards; the seat counts its own points, trumps and side controls.
#[test]
#[ignore = "needs PURE_DATA"]
fn suit_control_conventions() {
    let problem = problem(true, vec![Feature::Points, Feature::Trumps], vec![Feature::Points, Feature::Trumps]);
    let no = Telling { count: false, which: false, second: false, keys: false };
    let tellings = [
        no,
        Telling { count: true, ..no },
        Telling { which: true, ..no },
        Telling { which: true, second: true, ..no },
        Telling { which: true, keys: true, ..no },
        Telling { which: true, second: true, keys: true, ..no },
    ];
    let v = [1.0, 1.0];
    let ranges: Vec<usize> = std::env::var("RANGES").map_or(vec![1, 2, 3, 4], |r| r.split(',').map(|n| n.parse().unwrap()).collect());
    for telling in tellings {
        for &k in &ranges {
            let (thresholds, value) = problem.convention_by(Model::Boxes(telling), &v, k);
            println!(
                "ROW {:62} {k} ranges, {:4} messages: J {value:+.4}, points plus trumps from {thresholds:?}",
                telling.name(),
                k * telling.patterns()
            );
        }
        // The receiver's weights for two ranges, in the seat's points.
        let (thresholds, _) = problem.convention_by(Model::Boxes(telling), &v, 2);
        let messages = problem.messages(&v, &thresholds);
        let all: Vec<&Case> = problem.cases.iter().collect();
        let receiver = Receiver::new(&problem, Model::Boxes(telling), 2, &all, &messages);
        let slope = receiver.twelve[2];
        let weights: Vec<String> = receiver.twelve.iter().zip(&receiver.thirteen).map(|(a, b)| format!("{:+.2}/{:+.2}", a / slope, b / receiver.thirteen[2])).collect();
        println!("ROW   weights in points (12/13 tricks): ranges, my points, my trumps, my side aces or voids, my side kings or singletons, told: {}", weights.join(" "));
    }
}

/// Today's count for slams against human-sized counts that add what the
/// ranking found it lacks, each with lines by fit and one slope, fitted out
/// of fold, all seeing both hands; the weights of each in points of the count.
#[test]
#[ignore = "needs PURE_DATA"]
fn human_slam_counts() {
    for suits in [true, false] {
        let problem = problem(suits, vec![Feature::Points], vec![Feature::Points]);
        let zeros = vec![0; problem.cases.len()];
        println!("ROW {}: today's count {:+.4}; ceiling {:+.4}", if suits { "suits" } else { "notrump" }, problem.value(Model::Today, 1, &zeros), problem.value(Model::Ceiling(first(problem.rich_centres.len())), 1, &zeros));
        // Each case's gain by today's count, to compare two versions of it
        // case by case (a paired standard error).
        if let Ok(path) = std::env::var("DUMP_TODAY") {
            let chosen = problem.choices(Model::Today, 1, &zeros);
            let lines: Vec<String> = problem.cases.iter().zip(&chosen).map(|(c, &k)| format!("{}", c.gain[k])).collect();
            std::fs::write(format!("{path}-{}", if suits { "suits" } else { "notrump" }), lines.join("\n")).unwrap();
            // With the redeals, also what the choice gains on average over
            // them, which is far less noisy than the deal itself ("-" for a
            // case that was not solved again).
            if std::env::var("REDEAL_DATA").is_ok() {
                let redeals = redeals();
                let lines: Vec<String> = problem
                    .cases
                    .iter()
                    .zip(&chosen)
                    .map(|(c, &k)| averaged_gains(c, &redeals, problem.vulnerable).map_or("-".to_string(), |g| format!("{}", g[k])))
                    .collect();
                std::fs::write(format!("{path}-{}-averaged", if suits { "suits" } else { "notrump" }), lines.join("\n")).unwrap();
            }
            if std::env::var("ONLY_TODAY").is_ok() {
                continue;
            }
        }
        let base = if suits { 0b111 } else { 0b1 };
        for (name, set, gate) in [
            ("today's count, lines refitted, no gate", base, false),
            ("today's count, lines refitted", base, true),
            ("+ side suits with neither an ace nor a void", base | 1 << 3, true),
            ("+ and with neither a king nor a singleton", base | 1 << 3 | 1 << 4, true),
            ("+ aces or voids, and two key cards missing", base | 1 << 3 | 1 << 5, true),
            ("+ all three", base | 1 << 3 | 1 << 4 | 1 << 5, true),
        ] {
            let model = Model::Human(set, gate);
            let all: Vec<&Case> = problem.cases.iter().collect();
            let receiver = Receiver::new(&problem, model, 1, &all, &zeros);
            let names: Vec<usize> = (0..HUMAN.len()).filter(|j| set >> j & 1 == 1).collect();
            let weights: Vec<String> = names
                .iter()
                .enumerate()
                .skip(1)
                .map(|(p, &j)| format!("{} {:+.2}/{:+.2}", HUMAN[j], receiver.twelve[1 + p] / receiver.twelve[1], receiver.thirteen[1 + p] / receiver.thirteen[1]))
                .collect();
            println!(
                "ROW   {name:48} J {:+.4}; slope {:.3}/{:.3}, 12 tricks at {:+.2}, 13 at {:+.2}; {}",
                problem.value(model, 1, &zeros),
                receiver.twelve[1],
                receiver.thirteen[1],
                28.0 - receiver.twelve[0] / receiver.twelve[1],
                28.0 - receiver.thirteen[0] / receiver.thirteen[1],
                weights.join(", ")
            );
        }
    }
}

/// What each contract (game, small slam, grand) gains for `case` on average
/// over its redeals, if it was solved again.
fn averaged_gains(case: &Case, redeals: &Redeals, vulnerable: bool) -> Option<[f64; 3]> {
    let strain = STRAINS.iter().position(|&s| s == case.trumps).unwrap();
    let r = redeals.get(&(case.seed, case.side as usize, strain))?;
    let mut sum = [0.0; 3];
    for &t in r.iter().flatten() {
        let g = gains(vulnerable, case.trumps, t);
        (0..3).for_each(|c| sum[c] += g[c]);
    }
    Some(sum.map(|x| x / (2 * r.len()) as f64))
}

/// The share of the redeals and declarers of `case` that take at least
/// `tricks`, if it was solved again.
fn averaged_making(case: &Case, redeals: &Redeals, tricks: usize) -> Option<f64> {
    let strain = STRAINS.iter().position(|&s| s == case.trumps).unwrap();
    let r = redeals.get(&(case.seed, case.side as usize, strain))?;
    Some(r.iter().flatten().filter(|&&t| t >= tricks).count() as f64 / (2 * r.len()) as f64)
}

/// How well the slam lines fit the cases that were solved again, column by
/// column, for 12 and 13 tricks: the mean chance by the lines against the
/// share of the redeals that make, and the shift of the line (in points) and
/// the scale of its width that fit the redeals best, by likelihood with the
/// shares as soft answers.  The same fit to the deals' own results (half
/// for each declarer) says whether a difference is the labels or the sample,
/// which is only sides with 25 points or more together.  Slams that the
/// quick losers forbid are left out, as the lines' fit leaves them out.
fn calibration(problem: &Problem, redeals: &Redeals) {
    use super::{line, normal, SLAM};
    let columns: [(&str, Option<usize>); 4] = [("8 trumps", Some(8)), ("9 trumps", Some(9)), ("10 or more", Some(10)), ("notrump", None)];
    for (name, column) in columns {
        for (which, tricks) in [12usize, 13].into_iter().enumerate() {
            let Some((at, width, _)) = line(&SLAM, true, column, tricks) else { continue };
            // (count, the redeals' share, the deal's own result)
            let points: Vec<(f64, f64, f64)> = problem
                .cases
                .iter()
                .filter(|c| c.spare >= tricks)
                .filter(|c| c.trumps.map(|t| usize::from(c.mine.length[t] + c.partner.length[t]).min(10)) == column)
                .filter_map(|c| {
                    let count = super::slam_count(&c.mine, &c.partner, &HandValuation::MAX, c.trumps, true);
                    averaged_making(c, redeals, tricks).map(|p| (count, p, c.makes[which]))
                })
                .collect();
            if points.len() < 50 {
                continue;
            }
            let loss = |shift: f64, scale: f64, label: &dyn Fn(&(f64, f64, f64)) -> f64| -> f64 {
                points
                    .iter()
                    .map(|x| {
                        let q = normal((x.0 - at - shift) / (width * scale)).clamp(1e-9, 1.0 - 1e-9);
                        let p = label(x);
                        -(p * q.ln() + (1.0 - p) * (1.0 - q).ln())
                    })
                    .sum::<f64>()
                    / points.len() as f64
            };
            let best = |label: &dyn Fn(&(f64, f64, f64)) -> f64| -> (f64, f64, f64) {
                let mut best = (0.0, 1.0, f64::MAX);
                for i in -60..=60 {
                    for j in 0..=50 {
                        let (shift, scale) = (0.05 * f64::from(i), 0.6 + 0.02 * f64::from(j));
                        let l = loss(shift, scale, label);
                        if l < best.2 {
                            best = (shift, scale, l);
                        }
                    }
                }
                best
            };
            let mean = |f: &dyn Fn(&(f64, f64, f64)) -> f64| points.iter().map(f).sum::<f64>() / points.len() as f64;
            let by_lines = mean(&|x| normal((x.0 - at) / width));
            let (soft, own) = (best(&|x| x.1), best(&|x| x.2));
            println!(
                "ROW {name:10} {tricks} tricks, {:5} cases, line {at:.1} width {width:.2}: chance by the lines {by_lines:.3}, redeals {:.3}, deals {:.3}; best fit to the redeals: line {:+.2}, width x{:.2} (loss {:.4} against {:.4}); to the deals: line {:+.2}, width x{:.2}",
                points.len(),
                mean(&|x| x.1),
                mean(&|x| x.2),
                soft.0,
                soft.1,
                soft.2,
                loss(0.0, 1.0, &|x| x.1),
                own.0,
                own.1,
            );
        }
    }
}

/// [`calibration`] in suits and notrump.
#[test]
#[ignore = "needs PURE_DATA and REDEAL_DATA"]
fn slam_lines_against_the_redeals() {
    let redeals = redeals();
    for suits in [true, false] {
        calibration(&problem(suits, vec![Feature::Points], vec![Feature::Points]), &redeals);
    }
}

/// Conventions from the count for slams: partner tells a range of its part
/// of the count (its points, trumps beyond three, short suits and
/// unprotected honours) and something of its controls; the seat adds its own
/// part and counts the uncontrolled suits as far as it can.
#[test]
#[ignore = "needs PURE_DATA"]
fn count_conventions() {
    let ranges: Vec<usize> = std::env::var("RANGES").map_or(vec![1, 2, 3, 4], |r| r.split(',').map(|n| n.parse().unwrap()).collect());
    for suits in [true, false] {
        let own = if suits { vec![Feature::Trumps] } else { Vec::new() };
        let problem = problem(suits, own, Vec::new());
        let zeros = vec![0; problem.cases.len()];
        println!("ROW {}: {} cases; the count seeing partner's hand {:+.4}", if suits { "suits" } else { "notrump" }, problem.cases.len(), problem.value(Model::Today, 1, &zeros));
        let stats: Vec<f64> = problem.cases.iter().map(|c| c.split.partner).collect();
        for controls in [Controls::Nothing, Controls::HowMany, Controls::Which] {
            for &k in &ranges {
                let (thresholds, value) = problem.convention_on(Model::Counted(controls), stats.clone(), k);
                println!("ROW {controls:?}: {k} ranges, {:3} messages: J {value:+.4}, partner's part from {thresholds:?}", k * controls.patterns(suits));
            }
        }
    }
}

/// The weights of a count for slams fitted freely, with the parts of partner's
/// hand limited to what the bidding shows: its points (high-card, or with
/// length), its trumps, its controls (by cue bids, or Blackwood or Gerber)
/// and, where it splinters, its short suits.  Each set is fitted out of fold
/// for J, then on all the deals for the weights, in points of the count
/// (12 tricks / 13 tricks).
#[test]
#[ignore = "needs PURE_DATA"]
fn fit_slam_parts() {
    let bits = |parts: &[usize]| parts.iter().fold(0u64, |set, &j| set | 1 << j);
    for suits in [true, false] {
        let problem = problem(suits, Vec::new(), Vec::new());
        let zeros = vec![0; problem.cases.len()];
        println!("ROW {}: {} cases; today's count {:+.4}", if suits { "suits" } else { "notrump" }, problem.cases.len(), problem.value(Model::Today, 1, &zeros));
        let sets: Vec<(&str, Vec<usize>)> = if suits {
            vec![
                ("everything, as today", vec![0, 2, 3, 4, 5, 6, 7, 8, 9]),
                ("shown only: no partner's unprotected honours", vec![0, 2, 3, 4, 5, 7, 8, 9]),
                ("shown only, no splinters", vec![0, 2, 3, 5, 7, 8, 9]),
                ("shown only, + partner's long points", vec![0, 1, 2, 3, 4, 5, 7, 8, 9]),
                ("shown only, + the seat's long points", vec![0, 2, 3, 4, 5, 7, 8, 9, 10]),
                ("shown only, + both long points", vec![0, 1, 2, 3, 4, 5, 7, 8, 9, 10]),
                ("shown only, no controls", vec![0, 2, 3, 4, 5, 8, 9]),
            ]
        } else {
            vec![
                ("everything, as today", vec![0, 7]),
                ("+ the seat's unprotected honours", vec![0, 5, 7]),
                ("+ partner's long points", vec![0, 1, 7]),
                ("+ both long points", vec![0, 1, 7, 10]),
                ("no controls", vec![0]),
            ]
        };
        for (name, set) in sets {
            let model = Model::Parts(bits(&set));
            let all: Vec<&Case> = problem.cases.iter().collect();
            let receiver = Receiver::new(&problem, model, 1, &all, &zeros);
            let weights: Vec<String> = set
                .iter()
                .enumerate()
                .skip(1)
                .map(|(p, &j)| format!("{} {:+.2}/{:+.2}", PARTS[j], receiver.twelve[1 + p] / receiver.twelve[1], receiver.thirteen[1 + p] / receiver.thirteen[1]))
                .collect();
            println!(
                "ROW   {name:50} J {:+.4}; 12 tricks at {:+.2}, 13 at {:+.2}; {}",
                problem.value(model, 1, &zeros),
                28.0 - receiver.twelve[0] / receiver.twelve[1],
                28.0 - receiver.thirteen[0] / receiver.thirteen[1],
                weights.join(", ")
            );
        }
    }
}

/// The parts of a count for slams when partner's hand is told only as the
/// bidding tells it ([`told_cases`]), with what the seat could not know
/// beside them, for reference.
const TOLD: [&str; 26] = [
    "points, partner's exact high-card points (reference)",
    "points, the midpoint of partner's range",
    "points, the low end of partner's range",
    "points, partner's mean in its range",
    "the seat's short points",
    "partner's trumps beyond three, exact (reference)",
    "partner's trumps beyond three, the least told",
    "partner's trumps beyond three, the mean given the least",
    "partner's singletons and voids (splinters)",
    "the seat's unprotected honours",
    "partner's unprotected honours (reference)",
    "side suits that neither hand controls (cue bids)",
    "nine trumps (reference)",
    "ten or more trumps (reference)",
    "nine trumps, by the least told",
    "ten or more trumps, by the least told",
    "points told in lhcp",
    "partner's trumps beyond three (least told), when told in lhcp",
    "the seat's high-card points in partner's singletons and voids",
    "the seat's high-card points in partner's singletons and voids, but aces",
    "partner has a side singleton or void (a splinter)",
    "trumps beyond eight, by the least told",
    "the midpoint of partner's range alone, beyond what it counts in the points",
    "partner's trumps beyond two, the least told",
    "partner's trumps beyond two, the mean given the least, rounded",
    "trumps beyond eight, by the mean given the least, rounded",
];

/// Every case told each way the bidding might tell partner's hand: its
/// points as a range of `width` in high-card points, or with length points,
/// placed in each of the `width` ways that hold partner's value, and its
/// trumps as a least length, one of those from three (or its length, if
/// fewer, and never fewer than leave the seat a fit of eight) to its
/// length, picked by the case; its controls, by cue bids, are
/// known suit by suit.  The parts go in [`Case::parts`], in the order of
/// [`TOLD`].  Means are over all the cases, the seat's points and the range
/// alike (for points) and the seat's trumps and the least alike (for trumps).
fn told_cases(cases: &[Case], width: u8) -> Vec<Case> {
    told_cases_in(cases, width, &[0, 1])
}

/// The units in which [`told_cases_in`] may tell partner's points.
const UNITS: [&str; 6] = ["hcp", "lhcp", "shcp", "own AP", "own ASP", "lhcp less half the unprotected"];

/// Partner's points in one of [`UNITS`], rounded down: its high-card points,
/// lhcp, shcp, its own abridge points at `strain` ([`super::own_count`]), or
/// its own abridge slam points (high-card points, short suits and unprotected
/// honours, as [`super::SLAM_WEIGHTS`] counts them), or its lhcp less ½ for
/// each point of its unprotected honours.
fn in_unit(hand: &HandValuation, strain: Option<Suit>, unit: usize) -> u8 {
    use super::Part;
    match unit {
        0 => hand.hcp,
        1 => hand.lhcp,
        2 => hand.shcp2 / 2,
        3 => super::own_count(hand, strain).floor() as u8,
        5 => {
            let unprotected: u8 = Suit::ALL.into_iter().map(|s| hand.unprotected_in_suit[s]).sum();
            (f64::from(hand.lhcp) - f64::from(unprotected) / 2.0).floor() as u8
        }
        _ => {
            let (_, slam) = super::parts_by(&super::SLAM_WEIGHTS, hand, hand, hand, strain, true);
            (f64::from(hand.hcp) + slam[Part::Short as usize] + slam[Part::Unprotected as usize]).floor() as u8
        }
    }
}

/// [`told_cases`], with partner's points told in each of `units` (indices of
/// [`UNITS`]); the lhcp flag (16) marks lhcp alone.
fn told_cases_in(cases: &[Case], width: u8, units: &[usize]) -> Vec<Case> {
    use super::Part;
    use std::collections::HashMap;
    // The least length that partner may be told to have: three, or its
    // length if fewer, and never so few that the fit as the seat knows it
    // is short of eight, as no auction that reaches a slam in the suit
    // leaves the fit in doubt.  (Every case has a fit of eight or more.)
    let fewest = |case: &Case| -> u8 {
        case.trumps.map_or(0, |t| {
            let n = case.partner.length[t];
            n.min(3).max(8u8.saturating_sub(case.mine.length[t])).min(n)
        })
    };
    let least_of = |case: &Case, copy: usize| -> u8 {
        let n = case.trumps.map_or(0, |t| case.partner.length[t]);
        let from = fewest(case);
        let pick = (case.seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> 7).wrapping_add(copy as u64 * 7 + case.side as u64) % u64::from(n - from + 1);
        from + pick as u8
    };
    let mut points: HashMap<(usize, u8, u8), (f64, f64)> = HashMap::new();
    let mut trumps: HashMap<(u8, u8), (f64, f64)> = HashMap::new();
    for case in cases {
        for &u in units {
            let p = in_unit(&case.partner, case.trumps, u);
            for low in p.saturating_sub(width - 1)..=p {
                let e = points.entry((u, case.mine.hcp, low)).or_default();
                (e.0, e.1) = (e.0 + f64::from(p), e.1 + 1.0);
            }
        }
        if let Some(t) = case.trumps {
            let n = case.partner.length[t];
            for least in fewest(case)..=n {
                let e = trumps.entry((case.mine.length[t], least)).or_default();
                (e.0, e.1) = (e.0 + f64::from(n), e.1 + 1.0);
            }
        }
    }
    let mean = |(sum, n): (f64, f64)| sum / n;
    let mut out = Vec::new();
    for case in cases {
        let a = super::amounts(&case.mine, &case.partner, &case.partner, case.trumps, true).map(f64::from);
        let mine = f64::from(case.mine.hcp);
        let fit = case.trumps.map_or(0, |t| case.mine.length[t] + case.partner.length[t]);
        let flag = |x: bool| if x { 1.0 } else { 0.0 };
        let short: Vec<Suit> = case.trumps.map_or(Vec::new(), |t| side_suits(Some(t)).filter(|&s| case.partner.length[s] <= 1).collect());
        let mut copy = 0;
        for &u in units {
            let p = in_unit(&case.partner, case.trumps, u);
            for low in p.saturating_sub(width - 1)..=p {
                let least = least_of(case, copy);
                copy += 1;
                let my_trumps = case.trumps.map_or(0, |t| case.mine.length[t]);
                let told_fit = if case.trumps.is_some() { my_trumps + least } else { 0 };
                let trumps_mean = case.trumps.map_or(0.0, |_| (mean(trumps[&(my_trumps, least)]) - 3.0).max(0.0));
                let mut told = case.clone();
                // With `OPEN_RANGES`, the points are told only as at least
                // one of the minimums that bids commonly show, picked by the
                // case among those that partner's points reach, and the
                // midpoint is that minimum.
                let open = std::env::var("OPEN_RANGES").is_ok().then(|| {
                    let lows: Vec<u8> = [10, 12, 13, 15, 16].into_iter().filter(|&l| l <= p).collect();
                    lows[(case.seed.wrapping_mul(0x2545_F491_4F6C_DD1D) >> 11).wrapping_add(copy as u64) as usize % lows.len()]
                });
                told.parts = vec![
                    mine + f64::from(case.partner.hcp) - 28.0,
                    mine + open.map_or(f64::from(low) + f64::from(width - 1) / 2.0, f64::from) - 28.0,
                    mine + f64::from(low) - 28.0,
                    mine + mean(points[&(u, case.mine.hcp, low)]) - 28.0,
                    a[Part::Short as usize] / 2.0,
                    a[Part::PartnerTrumps as usize],
                    if case.trumps.is_some() { f64::from(least.saturating_sub(3)) } else { 0.0 },
                    trumps_mean,
                    a[Part::PartnerShort as usize] / 2.0,
                    a[Part::Unprotected as usize],
                    a[Part::PartnerUnprotected as usize],
                    a[Part::Uncontrolled as usize],
                    flag(fit == 9),
                    flag(fit >= 10),
                    flag(told_fit == 9),
                    flag(told_fit >= 10),
                    flag(u == 1),
                    if u == 1 && case.trumps.is_some() { f64::from(least.saturating_sub(3)) } else { 0.0 },
                    short.iter().map(|&s| f64::from(case.mine.hcp_in_suit[s])).sum(),
                    short.iter().map(|&s| f64::from(case.mine.hcp_in_suit[s]) - 4.0 * f64::from(case.mine.ace_in_suit[s])).sum(),
                    flag(!short.is_empty()),
                    f64::from(told_fit.saturating_sub(8)),
                    open.map_or(f64::from(low) + f64::from(width - 1) / 2.0, f64::from) - 14.0,
                    if case.trumps.is_some() { f64::from(least.saturating_sub(2)) } else { 0.0 },
                    case.trumps.map_or(0.0, |_| (mean(trumps[&(my_trumps, least)]).round() - 2.0).max(0.0)),
                    case.trumps.map_or(0.0, |_| (f64::from(my_trumps) + mean(trumps[&(my_trumps, least)]).round() - 8.0).max(0.0)),
                ];
                out.push(told);
            }
        }
    }
    out
}

/// The count for slams fitted freely with partner's hand told only as the
/// bidding tells it ([`told_cases`]): which of the low end, the midpoint and
/// the mean of partner's range to count, and what each part is worth, in
/// points of the count (12 tricks / 13 tricks), J out of fold.
/// `RANGE_WIDTH` (3) is how many points a told range spans.
#[test]
#[ignore = "needs PURE_DATA"]
fn fit_told_slam_parts() {
    let width: u8 = std::env::var("RANGE_WIDTH").map_or(3, |w| w.parse().unwrap());
    let bits = |parts: &[usize]| parts.iter().fold(0u64, |set, &j| set | 1 << j);
    for suits in [true, false] {
        let base = problem(suits, Vec::new(), Vec::new());
        let vulnerable = base.vulnerable;
        let problem = Problem::new(told_cases(&base.cases, width), Vec::new(), Vec::new(), vulnerable);
        let zeros = vec![0; problem.cases.len()];
        println!(
            "ROW {}: {} cases told {} ways each, ranges of {width}; today's count, seeing partner's hand, {:+.4}",
            if suits { "suits" } else { "notrump" },
            base.cases.len(),
            problem.cases.len() / base.cases.len().max(1),
            problem.value(Model::Today, 1, &zeros)
        );
        let sets: Vec<(&str, Vec<usize>)> = if suits {
            vec![
                ("seeing partner's hand, no partner's unprotected", vec![0, 4, 5, 8, 9, 11, 12, 13]),
                ("seeing partner's hand, as today", vec![0, 4, 5, 8, 9, 10, 11, 12, 13]),
                ("midpoint, least trumps", vec![1, 4, 6, 8, 9, 11, 14, 15]),
                ("low end, least trumps", vec![2, 4, 6, 8, 9, 11, 14, 15]),
                ("mean, least trumps", vec![3, 4, 6, 8, 9, 11, 14, 15]),
                ("mean, mean trumps", vec![3, 4, 7, 8, 9, 11, 14, 15]),
                ("midpoint, mean trumps", vec![1, 4, 7, 8, 9, 11, 14, 15]),
                ("midpoint, least trumps, lhcp flag", vec![1, 4, 6, 8, 9, 11, 14, 15, 16]),
                ("midpoint, least trumps, lhcp flag and its trumps", vec![1, 4, 6, 8, 9, 11, 14, 15, 16, 17]),
                ("midpoint, least trumps, no splinters", vec![1, 4, 6, 9, 11, 14, 15]),
                ("midpoint, lhcp, splinters, + my points there, free", vec![1, 4, 6, 8, 9, 11, 14, 15, 16, 18]),
                ("midpoint, lhcp, splinters, + my points there but aces, free", vec![1, 4, 6, 8, 9, 11, 14, 15, 16, 19]),
                ("midpoint, lhcp, splinter flag, my points there but aces, free", vec![1, 4, 6, 9, 11, 14, 15, 16, 19, 20]),
                ("midpoint, lhcp, splinter flag, my points there, free", vec![1, 4, 6, 9, 11, 14, 15, 16, 18, 20]),
                ("midpoint, least trumps, no controls", vec![1, 4, 6, 8, 9, 14, 15]),
            ]
        } else {
            vec![
                ("seeing partner's hand", vec![0, 11]),
                ("midpoint", vec![1, 11]),
                ("low end", vec![2, 11]),
                ("mean", vec![3, 11]),
                ("midpoint, lhcp flag", vec![1, 11, 16]),
                ("midpoint, no controls", vec![1]),
            ]
        };
        for (name, set) in sets {
            let model = Model::Parts(bits(&set));
            let all: Vec<&Case> = problem.cases.iter().collect();
            let receiver = Receiver::new(&problem, model, 1, &all, &zeros);
            let weights: Vec<String> = set
                .iter()
                .enumerate()
                .skip(1)
                .map(|(p, &j)| format!("{} {:+.2}/{:+.2}", TOLD[j], receiver.twelve[1 + p] / receiver.twelve[1], receiver.thirteen[1 + p] / receiver.thirteen[1]))
                .collect();
            println!(
                "ROW   {name:50} J {:+.4}; slope {:.3}/{:.3}; 12 tricks at {:+.2}, 13 at {:+.2}; {}",
                problem.value(model, 1, &zeros),
                receiver.twelve[1],
                receiver.thirteen[1],
                28.0 - receiver.twelve[0] / receiver.twelve[1],
                28.0 - receiver.thirteen[0] / receiver.thirteen[1],
                weights.join(", ")
            );
        }
    }
}

/// Human counts for slams with partner told in ranges ([`told_cases`]): each
/// is a sum of the parts of [`TOLD`] with round weights, and only its lines
/// are fitted (by the fit that the seat knows, its trumps and partner's least,
/// with lines of their own for a range told in lhcp), J out of fold.  The
/// lines are printed as the count that gives 50%, by 8, 9 and 10 trumps (or
/// notrump), for 12 and 13 tricks; the lhcp row is how much higher those
/// lines are when the range was in lhcp.  `RANGE_WIDTH` as for
/// [`fit_told_slam_parts`].
#[test]
#[ignore = "needs PURE_DATA"]
fn score_told_human_counts() {
    let width: u8 = std::env::var("RANGE_WIDTH").map_or(3, |w| w.parse().unwrap());
    for suits in [true, false] {
        let base = problem(suits, Vec::new(), Vec::new());
        let told = told_cases(&base.cases, width);
        // (name, weights by index of TOLD)
        let candidates: Vec<(&str, Vec<(usize, f64)>)> = if suits && std::env::var("SPLINTERS").is_ok() {
            let core = |extra: &[(usize, f64)]| -> Vec<(usize, f64)> { [&[(1, 1.0), (4, 1.0), (9, -0.5), (11, -1.5)], extra].concat() };
            vec![
                ("splinters 3/4", core(&[(8, 0.75)])),
                ("no splinter points", core(&[])),
                ("less my points in partner's short suits", core(&[(18, -1.0)])),
                ("less my points but aces there", core(&[(19, -1.0)])),
                ("splinters 3/4, less my points there", core(&[(8, 0.75), (18, -1.0)])),
                ("splinters 3/4, less my points but aces there", core(&[(8, 0.75), (19, -1.0)])),
                ("splinters 1/2, less my points but aces there", core(&[(8, 0.5), (19, -1.0)])),
                ("splinters 1, less half my points but aces there", core(&[(8, 1.0), (19, -0.5)])),
                ("splinters 1, less a quarter of my points but aces there", core(&[(8, 1.0), (19, -0.25)])),
                ("splinters 3/4, less a quarter of my points but aces there", core(&[(8, 0.75), (19, -0.25)])),
                ("splinters 1, less a quarter of all my points there", core(&[(8, 1.0), (18, -0.25)])),
            ]
        } else if suits {
            let core = |points: usize, splinter: f64, uncontrolled: f64, trumps: f64| -> Vec<(usize, f64)> {
                vec![(points, 1.0), (4, 1.0), (8, splinter), (9, -0.5), (11, uncontrolled), (6, trumps)]
            };
            vec![
                ("midpoint, splinters 3/4, uncontrolled -1 3/4", core(1, 0.75, -1.75, 0.0)),
                ("midpoint, splinters 1, uncontrolled -1 3/4", core(1, 1.0, -1.75, 0.0)),
                ("midpoint, splinters 1/2, uncontrolled -1 3/4", core(1, 0.5, -1.75, 0.0)),
                ("midpoint, splinters 3/4, uncontrolled -1 1/2", core(1, 0.75, -1.5, 0.0)),
                ("midpoint, splinters 3/4, uncontrolled -2", core(1, 0.75, -2.0, 0.0)),
                ("midpoint, splinters 1, uncontrolled -2", core(1, 1.0, -2.0, 0.0)),
                ("midpoint, + trumps beyond three 1/2", core(1, 0.75, -1.75, 0.5)),
                ("low end, splinters 3/4, uncontrolled -1 3/4", core(2, 0.75, -1.75, 0.0)),
                ("today's weights, midpoint (splinters 1, -1 1/2, trumps 1)", core(1, 1.0, -1.5, 1.0)),
            ]
        } else {
            vec![
                ("midpoint, no aces -1", vec![(1, 1.0), (11, -1.0)]),
                ("midpoint, no aces -1 1/4", vec![(1, 1.0), (11, -1.25)]),
                ("midpoint, no aces -1 1/2", vec![(1, 1.0), (11, -1.5)]),
                ("low end, no aces -1 1/4", vec![(2, 1.0), (11, -1.25)]),
            ]
        };
        println!("ROW {}: ranges of {width}", if suits { "suits" } else { "notrump" });
        for (name, weights) in candidates {
            let cases: Vec<Case> = told
                .iter()
                .map(|c| {
                    let mut c = c.clone();
                    let count = weights.iter().map(|&(j, w)| w * c.parts[j]).sum::<f64>();
                    // In place of the reference points, which no count here uses.
                    c.parts[0] = count;
                    c
                })
                .collect();
            let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
            let zeros = vec![0; problem.cases.len()];
            let splinters = suits && std::env::var("SPLINTERS").is_ok();
            for (lhcp, splinter_lines) in [(false, false), (true, false), (true, true)].into_iter().filter(|&(_, s)| splinters || !s) {
                let mut set = 1u64;
                if suits {
                    set |= 1 << 14 | 1 << 15;
                }
                if lhcp {
                    set |= 1 << 16;
                }
                if splinter_lines {
                    set |= 1 << 20;
                }
                let model = Model::Parts(set);
                let all: Vec<&Case> = problem.cases.iter().collect();
                let receiver = Receiver::new(&problem, model, 1, &all, &zeros);
                let line = |w: &[f64], extra: f64| 28.0 - (w[0] + extra) / w[1];
                let lines = |w: &[f64]| -> String {
                    if suits {
                        format!("{:.1} {:.1} {:.1}", line(w, 0.0), line(w, w[2]), line(w, w[3]))
                    } else {
                        format!("{:.1}", line(w, 0.0))
                    }
                };
                let shift = |w: &[f64]| {
                    let n = w.len() - 1 - usize::from(splinter_lines);
                    let mut out = if lhcp { format!(", lhcp +{:.2}", -w[n] / w[1]) } else { String::new() };
                    if splinter_lines {
                        out += &format!(", splinter {:+.2}", -w[n + 1] / w[1]);
                    }
                    out
                };
                let chosen = problem.choices(model, 1, &zeros);
                let splintered: Vec<f64> = problem.cases.iter().zip(&chosen).filter(|(c, _)| c.parts[20] > 0.0).map(|(c, &k)| c.gain[k]).collect();
                let on_splinters = format!("; on splinters J {:+.4} ({} cases)", splintered.iter().sum::<f64>() / splintered.len().max(1) as f64, splintered.len());
                println!(
                    "ROW   {name:58} {} J {:+.4}; 12 tricks at {}{}; 13 at {}{}; widths {:.2}/{:.2}{on_splinters}",
                    match (lhcp, splinter_lines) {
                        (_, true) => "lhcp and splinter lines",
                        (true, false) => "lhcp lines",
                        _ => "one set   ",
                    },
                    problem.value(model, 1, &zeros),
                    lines(&receiver.twelve),
                    shift(&receiver.twelve),
                    lines(&receiver.thirteen),
                    shift(&receiver.thirteen),
                    1.0 / receiver.twelve[1],
                    1.0 / receiver.thirteen[1]
                );
            }
        }
    }
}

/// The human count at a suit ([`score_told_human_counts`]: splinters at
/// full rate less half the seat's honours but aces there, an lhcp range
/// counted 1 lower) against round lines: fitted by the fit as the seat knows
/// it, or with a point added for each trump beyond eight and the lines fixed.
#[test]
#[ignore = "needs PURE_DATA"]
fn score_round_slam_lines() {
    let base = problem(true, Vec::new(), Vec::new());
    let told = told_cases(&base.cases, std::env::var("RANGE_WIDTH").map_or(3, |w| w.parse().unwrap()));
    let count = |c: &Case, beyond: f64| -> f64 {
        let w = [(1, 1.0), (4, 1.0), (9, -0.5), (11, -1.5), (8, 1.0), (19, -0.5), (16, -1.0), (21, beyond)];
        w.iter().map(|&(j, w)| w * c.parts[j]).sum()
    };
    let redeals = std::env::var("REDEAL_DATA").is_ok().then(redeals);
    for beyond in [0.0, 1.0] {
        let cases: Vec<Case> = told
            .iter()
            .map(|c| {
                let mut c = c.clone();
                c.parts[0] = count(&c, beyond);
                c
            })
            .collect();
        let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
        let zeros = vec![0; problem.cases.len()];
        let fitted = |set: u64| {
            let model = Model::Parts(set);
            let all: Vec<&Case> = problem.cases.iter().collect();
            let r = Receiver::new(&problem, model, 1, &all, &zeros);
            let line = |w: &[f64], extra: f64| 28.0 - (w[0] + extra) / w[1];
            let lines = |w: &[f64]| if w.len() > 2 { format!("{:.2} {:.2} {:.2}", line(w, 0.0), line(w, w[2]), line(w, w[3])) } else { format!("{:.2}", line(w, 0.0)) };
            println!(
                "ROW {} trumps beyond eight, lines fitted{}: J {:+.4}; 12 tricks at {}, 13 at {}; widths {:.2}/{:.2}{}",
                beyond,
                if set == 1 { "" } else { " by 8, 9, 10+" },
                problem.value(model, 1, &zeros),
                lines(&r.twelve),
                lines(&r.thirteen),
                1.0 / r.twelve[1],
                1.0 / r.thirteen[1],
                averaged_value(&problem, model, redeals.as_ref())
            );
        };
        fitted(1 | 1 << 14 | 1 << 15);
        fitted(1);
        if beyond > 0.0 {
            for lines in [[29.5, 33.5], [30.0, 34.0], [30.5, 34.5], [31.0, 35.0], [30.0, 34.5], [30.0, 33.5], [29.0, 33.0], [28.5, 32.5], [28.0, 32.0]] {
                let model = Model::Lines(lines, [3.75, 4.25]);
                println!("ROW 1 trumps beyond eight, lines fixed at {lines:?}: J {:+.4}{}", problem.value(model, 1, &zeros), averaged_value(&problem, model, redeals.as_ref()));
            }
        }
    }
}

/// The human count at notrump (the midpoint of partner's range, 1 less in
/// lhcp, less 1 for each suit with no ace) against round lines: fitted, or
/// with a bonus for notrump and the lines of the suits, 30 and 34.
#[test]
#[ignore = "needs PURE_DATA"]
fn score_round_notrump_lines() {
    let base = problem(false, Vec::new(), Vec::new());
    let told = told_cases(&base.cases, std::env::var("RANGE_WIDTH").map_or(3, |w| w.parse().unwrap()));
    let cases: Vec<Case> = told
        .iter()
        .map(|c| {
            let mut c = c.clone();
            c.parts[0] = c.parts[1] - c.parts[16] - c.parts[11];
            c
        })
        .collect();
    let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
    let zeros = vec![0; problem.cases.len()];
    let model = Model::Parts(1);
    let all: Vec<&Case> = problem.cases.iter().collect();
    let r = Receiver::new(&problem, model, 1, &all, &zeros);
    println!(
        "ROW lines fitted: J {:+.4}; 12 tricks at {:.2}, 13 at {:.2}; widths {:.2}/{:.2}",
        problem.value(model, 1, &zeros),
        28.0 - r.twelve[0] / r.twelve[1],
        28.0 - r.thirteen[0] / r.thirteen[1],
        1.0 / r.twelve[1],
        1.0 / r.thirteen[1]
    );
    let redeals = std::env::var("REDEAL_DATA").is_ok().then(redeals);
    println!("ROW   fitted lines{}", averaged_value(&problem, model, redeals.as_ref()));
    for bonus in [-0.5, 0.0, 0.5, 1.0, 1.5, 2.0] {
        let lines = [30.0 - bonus, 34.0 - bonus];
        let model = Model::Lines(lines, [3.0, 3.75]);
        println!("ROW +{bonus} for notrump, lines 30 and 34: J {:+.4}{}", problem.value(model, 1, &zeros), averaged_value(&problem, model, redeals.as_ref()));
    }
    println!("ROW lines 29.5 and 33: J {:+.4}", problem.value(Model::Lines([29.5, 33.0], [3.0, 3.75]), 1, &zeros));
}

/// With `REDEAL_DATA`, J by the gains averaged over each case's redeals, on
/// the cases that were solved again, and how many there are: far less noisy
/// than the deal itself.  Empty without it.
fn averaged_value(problem: &Problem, model: Model, redeals: Option<&Redeals>) -> String {
    let Some(redeals) = redeals else { return String::new() };
    let zeros = vec![0; problem.cases.len()];
    let chosen = problem.choices(model, 1, &zeros);
    let gains: Vec<f64> = problem.cases.iter().zip(&chosen).filter_map(|(c, &k)| averaged_gains(c, redeals, problem.vulnerable).map(|g| g[k])).collect();
    format!("; averaged over redeals {:+.4} ({} cases)", gains.iter().sum::<f64>() / gains.len().max(1) as f64, gains.len())
}

/// The count for slams fitted freely with partner's points told in each of
/// [`UNITS`] ([`told_cases_in`]), one unit at a time, J out of fold, with
/// each part's weight in points of the count (12 tricks / 13 tricks).  The
/// last part of some sets (22) weighs partner's told points apart from the
/// seat's own high-card points, as a number that holds short suits may be
/// worth less or more.  `RANGE_WIDTH` (3) is how many points a range spans,
/// and `TOLD_UNITS` which units, as indices of [`UNITS`] (all).
#[test]
#[ignore = "needs PURE_DATA"]
fn fit_told_units() {
    let width: u8 = std::env::var("RANGE_WIDTH").map_or(3, |w| w.parse().unwrap());
    let units: Vec<usize> = std::env::var("TOLD_UNITS").map_or((0..UNITS.len()).collect(), |u| u.split(',').map(|x| x.parse().unwrap()).collect());
    let bits = |parts: &[usize]| parts.iter().fold(0u64, |set, &j| set | 1 << j);
    for suits in [true, false] {
        let base = problem(suits, Vec::new(), Vec::new());
        let vulnerable = base.vulnerable;
        for &unit in &units {
            if !suits && unit == 2 {
                continue;
            }
            let problem = Problem::new(told_cases_in(&base.cases, width, &[unit]), Vec::new(), Vec::new(), vulnerable);
            let zeros = vec![0; problem.cases.len()];
            println!("ROW {} told in {}, ranges of {width}", if suits { "suits" } else { "notrump" }, UNITS[unit]);
            let sets: Vec<(&str, Vec<usize>)> = if suits {
                vec![
                    ("the count's parts", vec![1, 4, 8, 9, 11, 19, 21]),
                    ("the count's parts, partner apart", vec![1, 4, 8, 9, 11, 19, 21, 22]),
                    ("no splinters", vec![1, 4, 9, 11, 21]),
                    ("no splinters, partner apart", vec![1, 4, 9, 11, 21, 22]),
                ]
            } else {
                vec![("the count's parts", vec![1, 11]), ("partner apart", vec![1, 11, 22])]
            };
            for (name, set) in sets {
                let model = Model::Parts(bits(&set));
                let all: Vec<&Case> = problem.cases.iter().collect();
                let receiver = Receiver::new(&problem, model, 1, &all, &zeros);
                let weights: Vec<String> = set
                    .iter()
                    .enumerate()
                    .skip(1)
                    .map(|(p, &j)| format!("{} {:+.2}/{:+.2}", TOLD[j], receiver.twelve[1 + p] / receiver.twelve[1], receiver.thirteen[1 + p] / receiver.thirteen[1]))
                    .collect();
                println!(
                    "ROW   {name:36} J {:+.4}; slope {:.3}/{:.3}; 12 tricks at {:+.2}, 13 at {:+.2}; {}",
                    problem.value(model, 1, &zeros),
                    receiver.twelve[1],
                    receiver.thirteen[1],
                    28.0 - receiver.twelve[0] / receiver.twelve[1],
                    28.0 - receiver.thirteen[0] / receiver.thirteen[1],
                    weights.join(", ")
                );
            }
        }
    }
}

/// The count for people at a suit with less or nothing taken off for the side
/// suits that neither hand controls, leaving them to the quick losers (as
/// players find them by key-card asks and cue bids once the count says that
/// the strength is there), against lines fitted and round ones; and at
/// notrump with and without the suits with no ace.  `REDEAL_DATA` adds the
/// gains averaged over redeals.
#[test]
#[ignore = "needs PURE_DATA"]
fn score_counts_without_controls() {
    let redeals = std::env::var("REDEAL_DATA").is_ok().then(redeals);
    for suits in [true, false] {
        let base = problem(suits, Vec::new(), Vec::new());
        let told = told_cases(&base.cases, std::env::var("RANGE_WIDTH").map_or(3, |w| w.parse().unwrap()));
        let gated = told.iter().filter(|c| c.spare < 12).count();
        println!("ROW {}: {} cases, {:.1}% with too many quick losers for a small slam", if suits { "suits" } else { "notrump" }, told.len(), 100.0 * gated as f64 / told.len() as f64);
        let weights: Vec<f64> = if suits { vec![-1.5, -0.75, 0.0] } else { vec![-1.0, -0.5, 0.0] };
        for u in weights {
            let cases: Vec<Case> = told
                .iter()
                .map(|c| {
                    let mut c = c.clone();
                    c.parts[0] = if suits {
                        [(1, 1.0), (4, 1.0), (9, -0.5), (11, u), (8, 1.0), (19, -0.5), (16, -1.0), (21, 1.0)].iter().map(|&(j, w)| w * c.parts[j]).sum()
                    } else {
                        c.parts[1] - c.parts[16] + u * c.parts[11]
                    };
                    c
                })
                .collect();
            let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
            let zeros = vec![0; problem.cases.len()];
            let model = Model::Parts(1);
            let all: Vec<&Case> = problem.cases.iter().collect();
            let r = Receiver::new(&problem, model, 1, &all, &zeros);
            println!(
                "ROW   {u:+.2} a suit, lines fitted: J {:+.4}; 12 tricks at {:.2}, 13 at {:.2}; widths {:.2}/{:.2}{}",
                problem.value(model, 1, &zeros),
                28.0 - r.twelve[0] / r.twelve[1],
                28.0 - r.thirteen[0] / r.thirteen[1],
                1.0 / r.twelve[1],
                1.0 / r.thirteen[1],
                averaged_value(&problem, model, redeals.as_ref())
            );
            let widths = if suits { [3.75, 4.25] } else { [3.0, 3.75] };
            for lines in [[28.0, 34.0], [29.0, 34.0], [30.0, 34.0], [31.0, 34.0], [32.0, 34.0], [30.0, 35.0], [31.0, 35.0]] {
                let model = Model::Lines(lines, widths);
                println!("ROW   {u:+.2} a suit, lines fixed at {lines:?}: J {:+.4}{}", problem.value(model, 1, &zeros), averaged_value(&problem, model, redeals.as_ref()));
            }
        }
    }
}

/// The count for people at a suit with AP's trumps (a point for each of
/// partner's trumps beyond three, the least it has shown) in place of a point
/// for each trump beyond eight: with lines fitted, flat or by the fit as the
/// seat knows it (as AP's table is by fit), and round.
#[test]
#[ignore = "needs PURE_DATA"]
fn score_slam_count_with_aps_trumps() {
    let redeals = std::env::var("REDEAL_DATA").is_ok().then(redeals);
    let base = problem(true, Vec::new(), Vec::new());
    let told = told_cases(&base.cases, 3);
    for (name, trumps) in [("a point a trump beyond eight", 21), ("partner's trumps beyond three", 6)] {
        let cases: Vec<Case> = told
            .iter()
            .map(|c| {
                let mut c = c.clone();
                c.parts[0] = [(1, 1.0), (4, 1.0), (9, -0.5), (11, -1.5), (8, 1.0), (19, -0.5), (16, -1.0), (trumps, 1.0)].iter().map(|&(j, w)| w * c.parts[j]).sum();
                c
            })
            .collect();
        let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
        let zeros = vec![0; problem.cases.len()];
        for (lines, set) in [("flat", 1u64), ("by 8, 9, 10+", 1 | 1 << 14 | 1 << 15)] {
            let model = Model::Parts(set);
            let all: Vec<&Case> = problem.cases.iter().collect();
            let r = Receiver::new(&problem, model, 1, &all, &zeros);
            let line = |w: &[f64], extra: f64| 28.0 - (w[0] + extra) / w[1];
            let at = |w: &[f64]| if w.len() > 2 { format!("{:.2} {:.2} {:.2}", line(w, 0.0), line(w, w[2]), line(w, w[3])) } else { format!("{:.2}", line(w, 0.0)) };
            println!("ROW {name}, lines fitted {lines}: J {:+.4}; 12 tricks at {}, 13 at {}{}", problem.value(model, 1, &zeros), at(&r.twelve), at(&r.thirteen), averaged_value(&problem, model, redeals.as_ref()));
        }
        for lines in [[29.0, 33.0], [30.0, 34.0], [31.0, 35.0], [32.0, 36.0]] {
            let model = Model::Lines(lines, [3.75, 4.25]);
            println!("ROW {name}, lines fixed at {lines:?}: J {:+.4}{}", problem.value(model, 1, &zeros), averaged_value(&problem, model, redeals.as_ref()));
        }
    }
}

/// The count for people at a suit with partner's trumps counted as the
/// count for people counts them up to game, a point for each beyond two
/// (`people::SHAPE`), by the least partner has shown or by the mean given
/// that least: added to today's count (which has a point for each trump
/// beyond eight, and partner's splinters at the seat's rates less half the
/// seat's honours but aces there), freely weighted, and in place of the
/// point a trump beyond eight with the lines by the fit; and with the
/// splinters and the honours opposite them weighed afresh beside it.
#[test]
#[ignore = "needs PURE_DATA"]
fn score_slam_count_with_partners_trumps() {
    let redeals = std::env::var("REDEAL_DATA").is_ok().then(redeals);
    let base = problem(true, Vec::new(), Vec::new());
    let told = told_cases(&base.cases, 3);
    let missing_any = |c: &Case| -> f64 {
        let t = c.trumps.expect("a suit");
        f64::from(u8::from(c.parts[11] > 0.0 || c.mine.ace_in_suit[t] + c.partner.ace_in_suit[t] == 0))
    };
    // Today's count for people at a suit, but its trumps and its splinters.
    let core = |c: &Case| [(1, 1.0), (4, 1.0), (9, -0.5), (16, -1.0)].iter().map(|&(j, w)| w * c.parts[j]).sum::<f64>() - missing_any(c);
    let splinters = |c: &Case| c.parts[8] - 0.5 * c.parts[19];
    type Count<'a> = &'a dyn Fn(&Case) -> f64;
    let variants: [(&str, Count, Vec<usize>); 14] = [
        ("today: a point a trump beyond eight", &|c: &Case| core(c) + splinters(c) + c.parts[21], vec![]),
        ("today, + partner's trumps beyond two (least), free", &|c: &Case| core(c) + splinters(c) + c.parts[21], vec![23]),
        ("today, + partner's trumps beyond two (mean), free", &|c: &Case| core(c) + splinters(c) + c.parts[21], vec![24]),
        ("today, + partner's trumps beyond two (least) at 1", &|c: &Case| core(c) + splinters(c) + c.parts[21] + c.parts[23], vec![]),
        ("today, + partner's trumps beyond two (mean) at 1", &|c: &Case| core(c) + splinters(c) + c.parts[21] + c.parts[24], vec![]),
        ("partner's trumps beyond two (least) at 1, none beyond eight", &|c: &Case| core(c) + splinters(c) + c.parts[23], vec![]),
        ("partner's trumps beyond two (mean) at 1, none beyond eight", &|c: &Case| core(c) + splinters(c) + c.parts[24], vec![]),
        ("today, + partner's trumps beyond two (mean) at 1/2", &|c: &Case| core(c) + splinters(c) + c.parts[21] + 0.5 * c.parts[24], vec![]),
        ("today by the mean fit (as the robot counts)", &|c: &Case| core(c) + splinters(c) + c.parts[25], vec![]),
        ("today by the mean fit, + partner's trumps beyond two (mean), free", &|c: &Case| core(c) + splinters(c) + c.parts[25], vec![24]),
        ("today by the mean fit, + partner's trumps beyond two (mean) at 1/2", &|c: &Case| core(c) + splinters(c) + c.parts[25] + 0.5 * c.parts[24], vec![]),
        ("today, + partner's trumps beyond two (least) at 1/2", &|c: &Case| core(c) + splinters(c) + c.parts[21] + 0.5 * c.parts[23], vec![]),
        ("+ trumps (mean) at 1, splinters and honours there free", &|c: &Case| core(c) + c.parts[21] + c.parts[24], vec![8, 19]),
        ("+ trumps (mean) free, splinters and honours there free", &|c: &Case| core(c) + c.parts[21], vec![24, 8, 19]),
    ];
    for (name, count, free) in variants {
        let cases: Vec<Case> = told
            .iter()
            .map(|c| {
                let mut c = c.clone();
                c.parts[0] = count(&c);
                c
            })
            .collect();
        let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
        let zeros = vec![0; problem.cases.len()];
        let line = |w: &[f64], extra: f64| 28.0 - (w[0] + extra) / w[1];
        for (lines, by_fit) in [("flat", 0u64), ("by 8, 9, 10+", 1 << 14 | 1 << 15)] {
            let set = free.iter().fold(1 | by_fit, |set, &j| set | 1 << j);
            let model = Model::Parts(set);
            let all: Vec<&Case> = problem.cases.iter().collect();
            let r = Receiver::new(&problem, model, 1, &all, &zeros);
            // The weights come in the order of the set's bits: the count,
            // the fit's flags if any, then the free parts.
            let mut order: Vec<usize> = (0..64).filter(|&j| set & 1 << j != 0).collect();
            order.remove(0);
            let weights: Vec<String> = order
                .iter()
                .enumerate()
                .filter(|(_, j)| free.contains(j))
                .map(|(p, &j)| format!("{} {:+.2}/{:+.2}", TOLD[j], r.twelve[1 + p + 1] / r.twelve[1], r.thirteen[1 + p + 1] / r.thirteen[1]))
                .collect();
            let flag = |j: usize| 2 + order.iter().position(|&k| k == j).unwrap();
            let at = |w: &[f64]| if by_fit != 0 { format!("{:.2} {:.2} {:.2}", line(w, 0.0), line(w, w[flag(14)]), line(w, w[flag(15)])) } else { format!("{:.2}", line(w, 0.0)) };
            println!(
                "ROW {name}, lines fitted {lines}: J {:+.4}; 12 tricks at {}, 13 at {}; {}{}",
                problem.value(model, 1, &zeros),
                at(&r.twelve),
                at(&r.thirteen),
                weights.join(", "),
                averaged_value(&problem, model, redeals.as_ref())
            );
        }
        if name.contains("1/2") || name.starts_with("today: ") || name.ends_with("counts)") {
            for lines in [[30.0, 34.0], [30.5, 34.5], [31.0, 35.0], [31.5, 35.5]] {
                let model = Model::Lines(lines, [3.75, 4.25]);
                println!("ROW {name}, lines fixed at {lines:?}: J {:+.4}{}", problem.value(model, 1, &zeros), averaged_value(&problem, model, redeals.as_ref()));
            }
        }
    }
}

/// The count for people at a suit with a single point off when a first-round
/// control is missing, in place of 1½ for each side suit that neither hand
/// controls: a point for each such side suit, or one point if any suit,
/// trumps too, has neither an ace nor (outside trumps) a void in either hand,
/// as a key-card ask finds; against round lines.
#[test]
#[ignore = "needs PURE_DATA"]
fn score_a_point_for_a_missing_control() {
    let redeals = std::env::var("REDEAL_DATA").is_ok().then(redeals);
    let base = problem(true, Vec::new(), Vec::new());
    let told = told_cases(&base.cases, 3);
    let missing_any = |c: &Case| -> f64 {
        let t = c.trumps.expect("a suit");
        let trump_ace = c.mine.ace_in_suit[t] + c.partner.ace_in_suit[t] > 0;
        if c.parts[11] > 0.0 || !trump_ace {
            1.0
        } else {
            0.0
        }
    };
    type Controls<'a> = &'a dyn Fn(&Case) -> f64;
    let variants: [(&str, Controls); 4] = [
        ("1½ a side suit (as now)", &|c: &Case| -1.5 * c.parts[11]),
        ("1 a side suit", &|c: &Case| -c.parts[11]),
        ("1 if a side suit is missing", &|c: &Case| if c.parts[11] > 0.0 { -1.0 } else { 0.0 }),
        ("1 if any suit is missing, trumps too", &|c: &Case| -missing_any(c)),
    ];
    for (name, controls) in variants {
        let cases: Vec<Case> = told
            .iter()
            .map(|c| {
                let mut c = c.clone();
                c.parts[0] = [(1, 1.0), (4, 1.0), (9, -0.5), (8, 1.0), (19, -0.5), (16, -1.0), (21, 1.0)].iter().map(|&(j, w)| w * c.parts[j]).sum::<f64>() + controls(&c);
                c
            })
            .collect();
        let problem = Problem::new(cases, Vec::new(), Vec::new(), base.vulnerable);
        let zeros = vec![0; problem.cases.len()];
        let model = Model::Parts(1);
        let all: Vec<&Case> = problem.cases.iter().collect();
        let r = Receiver::new(&problem, model, 1, &all, &zeros);
        println!(
            "ROW {name}, lines fitted: J {:+.4}; 12 tricks at {:.2}, 13 at {:.2}{}",
            problem.value(model, 1, &zeros),
            28.0 - r.twelve[0] / r.twelve[1],
            28.0 - r.thirteen[0] / r.thirteen[1],
            averaged_value(&problem, model, redeals.as_ref())
        );
        for lines in [[29.5, 34.0], [30.0, 34.0], [30.5, 34.0]] {
            let model = Model::Lines(lines, [3.75, 4.25]);
            println!("ROW {name}, lines fixed at {lines:?}: J {:+.4}{}", problem.value(model, 1, &zeros), averaged_value(&problem, model, redeals.as_ref()));
        }
    }
}
