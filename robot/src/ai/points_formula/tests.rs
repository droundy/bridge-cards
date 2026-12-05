use super::*;
use crate::ai::datagen::STRAINS;
use crate::ai::tricks::TricksModel;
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
    assert_eq!(2, unprotected_honours(hand), "the singleton king and the doubleton queen");
    // A void counts only with two trumps, a singleton from three, a doubleton from four.
    assert_eq!([0, 1, 2, 3], [1, 2, 3, 4].map(|trumps| whole_short_points(trumps, 0)));
    assert_eq!([0, 0, 1, 2], [1, 2, 3, 4].map(|trumps| whole_short_points(trumps, 1)));
    assert_eq!([0, 0, 0, 1], [1, 2, 3, 4].map(|trumps| whole_short_points(trumps, 2)));
}

#[test]
fn chances_rise_with_the_tricks_lines_and_real_play_costs() {
    for table in [&HCP, &DECIMAL, &WHOLE] {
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
    for counting in [Counting::Hcp, Counting::Decimal, Counting::Whole] {
        assert!(game(counting, Play::Real) < game(counting, Play::DoubleDummy));
    }
    // Partner's four trumps add 1 and my doubleton diamond with four trumps 1.
    assert_eq!(25.0, count(Counting::Whole, &knowledge, spades, Declarer::Me));
    // Against their hearts my four of our six are a stack of one.
    assert_eq!(17.0 - 1.0, count(Counting::Whole, &knowledge, Some(Suit::Hearts), Declarer::Left));
}

#[test]
fn the_bidder_weighs_what_the_sheet_prints() {
    // 4M on 8 trumps in real play: the line is 24.8 + 0.5, the width 2.64.
    let chance = |points| chance_at(Counting::Whole, Play::Real, true, Some(8), 10, points).unwrap();
    assert_eq!([0.1, 0.2, 0.3, 0.45, 0.6, 0.75, 0.85, 0.9], [22.0, 23.0, 24.0, 25.0, 26.0, 27.0, 28.0, 29.0].map(chance));
    let sheet = sheet();
    assert!(sheet.contains("  4: ") && sheet.contains("| 25 45% | 26 60% |"), "{sheet}");
    // Whole points in real play are rounded to 5%, and nothing else is.
    let me: Cards = "S AK52 H QJ93 D 84 C 852".parse().unwrap();
    let partner: Cards = "S QJ43 H K2 D AK75 C 643".parse().unwrap();
    let knowledge = Knowledge::exact(me, partner);
    let spades = Some(Suit::Spades);
    let real = chance_of_making(Counting::Whole, Play::Real, &knowledge, spades, Declarer::Me, 10).unwrap();
    assert_eq!(chance(25.0), real);
    let decimal = chance_of_making(Counting::Decimal, Play::Real, &knowledge, spades, Declarer::Me, 10).unwrap();
    assert_ne!(0.0, (decimal * 20.0).fract());
    assert_eq!(None, chance_of_making(Counting::Whole, Play::Real, &knowledge, spades, Declarer::Me, 11));
}

/// Writes the [`sheet`] to `POINTS_SHEET`.
#[test]
#[ignore = "writes a file"]
fn write_points_sheet() {
    std::fs::write(std::env::var("POINTS_SHEET").expect("POINTS_SHEET"), sheet()).unwrap();
}

/// What [`score_points_formula`] adds up for one group of questions: for
/// each model, the log loss and the squared error of its chance of making,
/// how many of its chances were in doubt (above 10% and below 90%) and how
/// many of those called the contract right (made when above 50%); how many
/// it called right of all the chances, and of those where high-card points
/// alone are in doubt; and how many chances there were, and how many of
/// those high-card points alone are in doubt.
#[derive(Clone, Copy, Default)]
struct Sums {
    loss: [f64; 4],
    squared: [f64; 4],
    doubt: [f64; 4],
    right: [f64; 4],
    right_anywhere: [f64; 4],
    common: f64,
    right_in_common: [f64; 4],
    count: f64,
}

impl Sums {
    fn add(&mut self, other: &Sums) {
        for m in 0..4 {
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

/// The groups of [`score_points_formula`]: four by whose side declares and
/// notrump or a suit, then one for each level at a suit (1 to 5) and at
/// notrump (1 to 3).
const GROUPS: usize = 4 + 5 + 3;

/// Scores the points formula, by each counting, beside the stage-one model
/// in `TRICKS_MODEL`, on the test deals (seed 0 mod 5) of `TRICKS_DATA`:
/// every seat with partner's points and trumps known exactly, every
/// declarer and strain, and every contract from the one level to game, by
/// the log loss and the squared error of the chance of making it, double
/// dummy as the data are; and, for each level, where a model's chance was
/// above 10% and below 90%, how often its call (to make when above 50%) was
/// right.
#[test]
#[ignore = "reads the data for a minute"]
fn score_points_formula() {
    let model = TricksModel::from_text(&std::fs::read_to_string(std::env::var("TRICKS_MODEL").expect("TRICKS_MODEL")).unwrap()).expect("a model");
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .collect();
    let countings = [Counting::Hcp, Counting::Decimal, Counting::Whole];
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
                        let chances = model.chances(&knowledge, strain, declarer);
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
                                    let right = f64::from(u8::from((p > 0.5) == made));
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
                            for (m, &counting) in countings.iter().enumerate() {
                                add(m, chance_of_making(counting, Play::DoubleDummy, &knowledge, strain, declarer, tricks).unwrap());
                            }
                            add(3, chances[tricks..].iter().sum());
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
    println!("{:>14} {:>17} {:>17} {:>17} {:>17}", "", "hcp only", "decimal", "whole", "stage one");
    for (name, sums) in ["we declare a suit", "we declare NT", "they declare a suit", "they declare NT"].iter().zip(&sums[..4]) {
        all.add(sums);
        let cells: Vec<String> = (0..4).map(|m| format!("{:.4} ({:.4})", sums.loss[m] / sums.count, sums.squared[m] / sums.count)).collect();
        println!("{name:>20} {}   [{} chances]", cells.join(" "), sums.count);
    }
    let cells: Vec<String> = (0..4).map(|m| format!("{:.4} ({:.4})", all.loss[m] / all.count, all.squared[m] / all.count)).collect();
    println!("{:>20} {}", "all", cells.join(" "));
    println!("where a model's chance is above 10% and below 90%: the share of the chances there, and how often its call was right:");
    println!("{:>14} {:>17} {:>17} {:>17} {:>17}", "", "hcp only", "decimal", "whole", "stage one");
    let names = ["1 of a suit", "2 of a suit", "3 of a suit", "4 of a suit", "5 of a suit", "1NT", "2NT", "3NT"];
    for (name, sums) in names.iter().zip(&sums[4..]) {
        let cells: Vec<String> = (0..4).map(|m| format!("{:5.1}%: {:5.1}%", 100.0 * sums.doubt[m] / sums.count, 100.0 * sums.right[m] / sums.doubt[m])).collect();
        println!("{name:>14} {}", cells.join("  "));
    }
    println!("how often each model's call was right, of all the chances and of those where high-card points alone are in doubt (their share):");
    for (name, sums) in names.iter().zip(&sums[4..]) {
        let cells: Vec<String> = (0..4).map(|m| format!("{:5.1}%  {:5.1}%", 100.0 * sums.right_anywhere[m] / sums.count, 100.0 * sums.right_in_common[m] / sums.common)).collect();
        println!("{name:>14} {}   ({:.1}%)", cells.join("   "), 100.0 * sums.common / sums.count);
    }
}
