use super::*;
use bridge_deck::Cards;
use display_as::{format_as, HTML};
use crate::ai::datagen::STRAINS;
use crate::Seat;
use rayon::prelude::*;

#[test]
fn the_normal_curve_is_right() {
    assert!((normal(0.0) - 0.5).abs() < 1e-7);
    assert!((normal(1.0) - 0.841_344_75).abs() < 1e-6);
    assert!((normal(-1.281_551_6) - 0.1).abs() < 1e-6);
}

#[test]
fn honours_and_short_suits_count_as_the_tables_say() {
    let hand: Cards = "S K H Q2 D J9876 C A98765".parse().unwrap();
    let unprotected = amounts(&hand.values(), &HandValuation::MIN, None, true)[Part::Unprotected as usize];
    assert_eq!(3, unprotected, "2 of the singleton king and 1 of the doubleton queen");
    // A void counts only with two trumps, a singleton from three, a doubleton from four.
    assert_eq!([0, 1, 2, 3], [1, 2, 3, 4].map(|trumps| whole_short_points(trumps, 0)));
    assert_eq!([0, 0, 1, 2], [1, 2, 3, 4].map(|trumps| whole_short_points(trumps, 1)));
    assert_eq!([0, 0, 0, 1], [1, 2, 3, 4].map(|trumps| whole_short_points(trumps, 2)));
}

#[test]
fn chances_rise_with_the_tricks_lines_and_real_play_costs() {
    for table in [&HCP, &WHOLE] {
        for (lines, width) in table.suit.iter().flatten() {
            assert!(lines.windows(2).all(|w| w[0] < w[1]) && *width > 0.0);
        }
        for (lines, width) in &table.notrump {
            assert!(lines.windows(2).all(|w| w[0] < w[1]) && *width > 0.0);
        }
    }
    // 10 hcp and four spades opposite 13 and four: 23 points and 8 trumps.
    let me: Cards = "S AK52 H QJ93 D 84 C 852".parse().unwrap();
    let partner: Cards = "S QJ43 H K2 D AK75 C 643".parse().unwrap();
    let knowledge = Knowledge::exact(me, partner);
    let spades = Some(Suit::Spades);
    assert_eq!(None, chance_of_making(Counting::Hcp, Play::DoubleDummy, &knowledge, spades, Declarer::Me, 11));
    let game = |counting, play| chance_of_making(counting, play, &knowledge, spades, Declarer::Me, 10).unwrap();
    // 23 against a line of 22.8.
    assert!((game(Counting::Hcp, Play::DoubleDummy) - normal(0.2 / 2.78)).abs() < 1e-12);
    assert!(game(Counting::Hcp, Play::Real) < game(Counting::Hcp, Play::DoubleDummy));
    // In whole points real play raises the thresholds, but not always by
    // enough to round to another.
    assert_eq!(Some(25), threshold(Play::DoubleDummy, true, Some(8), 10));
    assert_eq!(Some(26), threshold(Play::Real, true, Some(8), 10));
    assert_eq!(Some(24), threshold(Play::Real, true, None, 9));
    assert_eq!(Some(24), threshold(Play::DoubleDummy, true, None, 9));
    // Partner's four trumps add 1, my doubleton diamond with four trumps 1,
    // and my ace and king of trumps ⅞.
    assert_eq!(25.875, count(Counting::Whole, &knowledge, spades, Declarer::Me));
    // Against their hearts my four of our six are a stack of one, and my
    // queen and jack of them take ⅜ more.
    assert_eq!(17.0 - 1.0 - 0.375, count(Counting::Whole, &knowledge, Some(Suit::Hearts), Declarer::Left));
}

#[test]
fn the_bidder_weighs_what_the_sheet_prints() {
    let row: Vec<u8> = (-SHEET_OFFSETS..=SHEET_OFFSETS).map(percent_by_offset).collect();
    assert_eq!(vec![1, 2, 4, 8, 14, 24, 36, 50, 64, 76, 86, 92, 96, 98, 99], row);
    assert_eq!((1, 99), (percent_by_offset(-20), percent_by_offset(20)));
    // A count between whole points takes the chance as far between: a half
    // between 36% and 50% is 43%.
    assert!((chance_by_offset(-0.5) - 0.43).abs() < 1e-12);
    // 4M on 8 trumps in real play: the line is 25.3 + 0.5, so the threshold is 26.
    assert_eq!(Some(26), threshold(Play::Real, true, Some(8), 10));
    let chance = |points| chance_at(Counting::Whole, Play::Real, true, Some(8), 10, points).unwrap();
    assert_eq!([0.08, 0.36, 0.64], [22.0, 25.0, 27.0].map(chance));
    let me: Cards = "S AK52 H QJ93 D 84 C 852".parse().unwrap();
    let partner: Cards = "S QJ43 H K2 D AK75 C 643".parse().unwrap();
    let knowledge = Knowledge::exact(me, partner);
    let spades = Some(Suit::Spades);
    // 25⅞ is an eighth below the threshold of 26.
    let made = chance_of_making(Counting::Whole, Play::Real, &knowledge, spades, Declarer::Me, 10).unwrap();
    assert!((made - (0.5 - 0.14 / 8.0)).abs() < 1e-12, "{made}");
    assert_eq!(None, chance_of_making(Counting::Whole, Play::Real, &knowledge, spades, Declarer::Me, 11));
    // The sheet prints the same thresholds and row.
    let html = format_as!(HTML, Sheet::new()).into_string();
    assert!(html.contains("<td class=\"game\">26</td>") && html.contains("<td class=\"zero\">50%</td>"), "{html}");
}

/// Writes the [`Sheet`], as HTML, to `POINTS_SHEET`.
#[test]
#[ignore = "writes a file"]
fn write_points_sheet() {
    std::fs::write(std::env::var("POINTS_SHEET").expect("POINTS_SHEET"), format_as!(HTML, Sheet::new()).into_string()).unwrap();
}

/// What [`score_points_formula`] adds up for one group of questions: for
/// each model, the log loss and the squared error of its chance of making,
/// how many of its chances were in doubt (above 10% and below 90%) and how
/// many of those called the contract right (made when above 50%, and half
/// right at 50%); how many it called right of all the chances, and of those
/// where high-card points alone are in doubt; and how many chances there
/// were, and how many of those high-card points alone are in doubt.
#[derive(Clone, Copy, Default)]
struct Sums {
    loss: [f64; MODELS],
    squared: [f64; MODELS],
    doubt: [f64; MODELS],
    right: [f64; MODELS],
    right_anywhere: [f64; MODELS],
    common: f64,
    right_in_common: [f64; MODELS],
    count: f64,
}

impl Sums {
    fn add(&mut self, other: &Sums) {
        for m in 0..MODELS {
            self.loss[m] += other.loss[m];
            self.squared[m] += other.squared[m];
            self.doubt[m] += other.doubt[m];
            self.right[m] += other.right[m];
            self.right_anywhere[m] += other.right_anywhere[m];
            self.right_in_common[m] += other.right_in_common[m];
        }
        self.common += other.common;
        self.count += other.count;
    }
}

/// The models of [`score_points_formula`]: high-card points alone, the
/// whole count by the normal curve of its own line and width, and the
/// [`Sheet`]'s thresholds and row of chances.
const MODELS: usize = 3;

/// The groups of [`score_points_formula`]: four by whose side declares and
/// notrump or a suit, then one for each level at a suit (1 to 5) and at
/// notrump (1 to 3).
const GROUPS: usize = 4 + 5 + 3;

/// Scores the points formula, by each counting and by the sheet's
/// thresholds and row of chances (double dummy), on the test deals (seed 0 mod 5) of `TRICKS_DATA`:
/// every seat with partner's points and trumps known exactly, every
/// declarer and strain, and every contract from the one level to game, by
/// the log loss and the squared error of the chance of making it, double
/// dummy as the data are; and, for each level, where a model's chance was
/// above 10% and below 90%, how often its call (to make when above 50%) was
/// right.
#[test]
#[ignore = "reads the data for a minute"]
fn score_points_formula() {
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .collect();
    // Groups: our suit, our notrump, their suit, their notrump.
    let sums = lines
        .par_iter()
        .map(|line| {
            let mut sums = [Sums::default(); GROUPS];
            let record: serde_json::Value = serde_json::from_str(line).unwrap();
            if !record["seed"].as_u64().unwrap().is_multiple_of(5) {
                return sums;
            }
            let hand = |seat: Seat| record["hands"][seat.name()].as_str().unwrap().parse::<Cards>().unwrap();
            for me in [Seat::South, Seat::West, Seat::North, Seat::East] {
                let knowledge = Knowledge::exact(hand(me), hand(me + 2));
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let taken = record["tricks"][declarer.seat(me).name()][s].as_u64().unwrap() as usize;
                        for tricks in 7..=game_tricks(strain) {
                            let level = if strain.is_none() { 9 } else { 4 } + tricks - 7;
                            let groups = [2 * usize::from(!declarer.ours()) + usize::from(strain.is_none()), level];
                            let made = taken >= tricks;
                            let hcp = chance_of_making(Counting::Hcp, Play::DoubleDummy, &knowledge, strain, declarer, tricks).unwrap();
                            let common = hcp > 0.1 && hcp < 0.9;
                            let mut add = |m: usize, p: f64| {
                                let p = p.clamp(1e-6, 1.0 - 1e-6);
                                let y = f64::from(u8::from(made));
                                for g in groups {
                                    sums[g].loss[m] -= y * p.ln() + (1.0 - y) * (1.0 - p).ln();
                                    sums[g].squared[m] += (p - y).powi(2);
                                    // A chance of one half calls neither way: half right.
                                    let right = if p == 0.5 { 0.5 } else { f64::from(u8::from((p > 0.5) == made)) };
                                    sums[g].right_anywhere[m] += right;
                                    if p > 0.1 && p < 0.9 {
                                        sums[g].doubt[m] += 1.0;
                                        sums[g].right[m] += right;
                                    }
                                    if common {
                                        sums[g].right_in_common[m] += right;
                                    }
                                }
                            };
                            add(0, hcp);
                            let whole = count(Counting::Whole, &knowledge, strain, declarer);
                            let fit = strain.map(|trumps| {
                                let ours = knowledge.hand.in_suit(trumps).len() + usize::from(knowledge.partner.0.length[trumps]);
                                if declarer.ours() { ours } else { 13 - ours }
                            });
                            add(1, curve(Counting::Whole, Play::DoubleDummy, declarer.ours(), fit, tricks, whole).unwrap());
                            add(2, chance_of_making(Counting::Whole, Play::DoubleDummy, &knowledge, strain, declarer, tricks).unwrap());
                            for g in groups {
                                sums[g].count += 1.0;
                                sums[g].common += f64::from(u8::from(common));
                            }
                        }
                    }
                }
            }
            sums
        })
        .reduce(
            || [Sums::default(); GROUPS],
            |mut a, b| {
                for (a, b) in a.iter_mut().zip(&b) {
                    a.add(b);
                }
                a
            },
        );
    let mut all = Sums::default();
    println!("log loss (and squared error) of the chance of making each contract from the one level to game, a chance:");
    println!("{:>14} {:>17} {:>17} {:>17}", "", "hcp only", "whole", "sheet");
    for (name, sums) in ["we declare a suit", "we declare NT", "they declare a suit", "they declare NT"].iter().zip(&sums[..4]) {
        all.add(sums);
        let cells: Vec<String> = (0..MODELS).map(|m| format!("{:.4} ({:.4})", sums.loss[m] / sums.count, sums.squared[m] / sums.count)).collect();
        println!("{name:>20} {}   [{} chances]", cells.join(" "), sums.count);
    }
    let cells: Vec<String> = (0..MODELS).map(|m| format!("{:.4} ({:.4})", all.loss[m] / all.count, all.squared[m] / all.count)).collect();
    println!("{:>20} {}", "all", cells.join(" "));
    println!("where a model's chance is above 10% and below 90%: the share of the chances there, and how often its call was right:");
    println!("{:>14} {:>17} {:>17} {:>17}", "", "hcp only", "whole", "sheet");
    let names = ["1 of a suit", "2 of a suit", "3 of a suit", "4 of a suit", "5 of a suit", "1NT", "2NT", "3NT"];
    for (name, sums) in names.iter().zip(&sums[4..]) {
        let cells: Vec<String> = (0..MODELS).map(|m| format!("{:5.1}%: {:5.1}%", 100.0 * sums.doubt[m] / sums.count, 100.0 * sums.right[m] / sums.doubt[m])).collect();
        println!("{name:>14} {}", cells.join("  "));
    }
    println!("how often each model's call was right, of all the chances and of those where high-card points alone are in doubt (their share):");
    for (name, sums) in names.iter().zip(&sums[4..]) {
        let cells: Vec<String> = (0..MODELS).map(|m| format!("{:5.1}%  {:5.1}%", 100.0 * sums.right_anywhere[m] / sums.count, 100.0 * sums.right_in_common[m] / sums.common)).collect();
        println!("{name:>14} {}   ({:.1}%)", cells.join("   "), 100.0 * sums.common / sums.count);
    }
}

/// A moment of the auction of a test deal, for [`score_two_stage_formula`]:
/// what the seat knows then, partner's real hand, the auction so far and
/// the double-dummy tricks of each declarer by [`STRAINS`].
struct Moment {
    seed: u64,
    knowledge: Knowledge,
    partner: Cards,
    seat: Seat,
    dealer: Seat,
    history: Vec<crate::Bid>,
    system: crate::BiddingSystem,
    tricks: [[u8; 5]; 4],
}

/// One moment of the auction of the deal of `line` (a call but the last
/// three passes, chosen by the deal's seed).
fn moment(line: &str) -> Moment {
    use crate::ai::datagen::{parse_call, parse_seat, parse_system};
    use rand::{Rng, SeedableRng};
    let record: serde_json::Value = serde_json::from_str(line).unwrap();
    let seed = record["seed"].as_u64().unwrap();
    let system = parse_system(record["system"].as_str().unwrap()).unwrap();
    let dealer = parse_seat(record["dealer"].as_str().unwrap()).unwrap();
    let bids: Vec<crate::Bid> = record["auction"].as_str().unwrap().split(' ').map(|c| parse_call(c).unwrap()).collect();
    let hand = |seat: Seat| record["hands"][seat.name()].as_str().unwrap().parse::<Cards>().unwrap();
    let i = rand::rngs::StdRng::seed_from_u64(seed ^ 0x7ac1).gen_range(0..bids.len() - 3);
    let seat = dealer + i;
    let knowledge = Knowledge::new(&system.convention(), dealer, &bids[..i], seat, hand(seat));
    let tricks = Declarer::ALL.map(|d| std::array::from_fn(|s| record["tricks"][d.seat(seat).name()][s].as_u64().unwrap() as u8));
    Moment { seed, knowledge, partner: hand(seat + 2), seat, dealer, history: bids[..i].to_vec(), system, tricks }
}

/// Scores the second stage, the whole count averaged over partner's hands
/// dealt to fit the auction, on a moment of the auction of each test deal
/// (seed 0 mod 5) of `TRICKS_DATA`: for every declarer and strain, the
/// chance of making each contract from the one level to game, by its log
/// loss and squared error, by whose side declares and notrump or a suit.
/// Partner's hands are dealt `TRICKS_DEALT` (200) times and replayed by the
/// robot's system on the first `TRICKS_REPLAYED` (10,000) moments, double
/// dummy as the data are; beside them, high-card points alone averaged the
/// same way, and the whole count told partner's real hand, the best that a
/// second stage could do.  On `PLAY_THREADS` (6) threads.
#[test]
#[ignore = "deals hands for every test moment for minutes"]
fn score_two_stage_formula() {
    use crate::ai::ensemble::{closest, Replay, OVERSAMPLE};
    use rand::SeedableRng;
    let var = |name: &str, default: &str| std::env::var(name).unwrap_or_else(|_| default.to_string());
    let dealt: usize = var("TRICKS_DEALT", "200").parse().unwrap();
    let replayed: usize = var("TRICKS_REPLAYED", "10000").parse().unwrap();
    let threads: usize = var("PLAY_THREADS", "6").parse().unwrap();
    let pool = rayon::ThreadPoolBuilder::new().num_threads(threads).build().unwrap();
    let started = std::time::Instant::now();
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .filter(|line| serde_json::from_str::<serde_json::Value>(line).unwrap()["seed"].as_u64().unwrap().is_multiple_of(5))
        .take(replayed)
        .collect();
    let moments: Vec<Moment> = pool.install(|| lines.par_iter().map(|line| moment(line)).collect());
    const NAMES: [&str; 3] = ["hcp", "whole", "whole, real hand"];
    // Sums of the log loss, the squared error and the count, by model and
    // kind of question.
    let sums: Vec<[[f64; 3]; 4]> = pool.install(|| {
        moments
            .par_iter()
            .map(|moment| {
                let mut sums = [[[0.0; 3]; 4]; NAMES.len()];
                let knowledge = &moment.knowledge;
                let mut rng = rand::rngs::StdRng::seed_from_u64(moment.seed ^ 0x2_57a9e);
                let calls = [1, 2, 3].map(|k| (0..moment.history.len()).filter(|&i| moment.dealer + i == moment.seat + k).collect::<Vec<_>>());
                let replay = Replay::new(moment.system.table(), &moment.history, &calls, [Cards::EMPTY; 3]);
                let deals = closest(knowledge.deals(&mut rng, dealt * OVERSAMPLE), dealt, |d| replay.calls_missed(&[d[1], d[2], d[3]]));
                let partners: Vec<Knowledge> = deals.iter().map(|d| Knowledge::exact(knowledge.hand, d[2])).collect();
                let real = Knowledge::exact(knowledge.hand, moment.partner);
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let taken = moment.tricks[declarer as usize][s] as usize;
                        for tricks in 7..=game_tricks(strain) {
                            let formula = |counting, partner: &Knowledge| chance_of_making(counting, Play::DoubleDummy, partner, strain, declarer, tricks).unwrap();
                            let mean = |counting| partners.iter().map(|p| formula(counting, p)).sum::<f64>() / partners.len() as f64;
                            let chances = [mean(Counting::Hcp), mean(Counting::Whole), formula(Counting::Whole, &real)];
                            let made = f64::from(u8::from(taken >= tricks));
                            for (m, &p) in chances.iter().enumerate() {
                                let p: f64 = p.clamp(1e-6, 1.0 - 1e-6);
                                let sum = &mut sums[m][kind(strain, declarer.ours())];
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
    println!("{} test moments, partner's hands dealt {dealt} times and replayed, in {:.0} s", moments.len(), started.elapsed().as_secs_f64());
    println!("log loss (squared error) of the chance of making each contract from the one level to game, double dummy, a chance:");
    println!("{:>20} {}", "", NAMES.map(|n| format!("{n:>17}")).join(""));
    for (k, name) in KINDS.iter().chain(&["all"]).enumerate() {
        let cells: Vec<String> = sums
            .iter()
            .map(|by_kind| {
                let s = if k == 4 { by_kind.iter().fold([0.0; 3], |a, b| [a[0] + b[0], a[1] + b[1], a[2] + b[2]]) } else { by_kind[k] };
                format!("{:>8.4} ({:.4})", s[0] / s[2], s[1] / s[2])
            })
            .collect();
        println!("{name:>20} {}", cells.join(" "));
    }
}
