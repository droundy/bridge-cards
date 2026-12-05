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

/// What [`score_points_formula`] adds up for one group of questions: for
/// each model, the log loss and the squared error of its chance of making,
/// and how many chances there were.
#[derive(Clone, Copy, Default)]
struct Sums {
    loss: [f64; 4],
    squared: [f64; 4],
    count: f64,
}

impl Sums {
    fn add(&mut self, other: &Sums) {
        for m in 0..4 {
            self.loss[m] += other.loss[m];
            self.squared[m] += other.squared[m];
        }
        self.count += other.count;
    }
}

/// Scores the points formula, by each counting, beside the stage-one model
/// in `TRICKS_MODEL`, on the test deals (seed 0 mod 5) of `TRICKS_DATA`:
/// every seat with partner's points and trumps known exactly, every
/// declarer and strain, and every contract from the one level to game, by
/// the log loss and the squared error of the chance of making it, double
/// dummy as the data are.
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
            let mut sums = [Sums::default(); 4];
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
                        let group = &mut sums[2 * usize::from(!declarer.ours()) + usize::from(strain.is_none())];
                        for tricks in 7..=game_tricks(strain) {
                            let made = f64::from(u8::from(taken >= tricks));
                            let mut add = |m: usize, p: f64| {
                                let p = p.clamp(1e-6, 1.0 - 1e-6);
                                group.loss[m] -= made * p.ln() + (1.0 - made) * (1.0 - p).ln();
                                group.squared[m] += (p - made).powi(2);
                            };
                            for (m, &counting) in countings.iter().enumerate() {
                                add(m, chance_of_making(counting, Play::DoubleDummy, &knowledge, strain, declarer, tricks).unwrap());
                            }
                            add(3, chances[tricks..].iter().sum());
                            group.count += 1.0;
                        }
                    }
                }
            }
            sums
        })
        .reduce(
            || [Sums::default(); 4],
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
    for (name, sums) in ["we declare a suit", "we declare NT", "they declare a suit", "they declare NT"].iter().zip(&sums) {
        all.add(sums);
        let cells: Vec<String> = (0..4).map(|m| format!("{:.4} ({:.4})", sums.loss[m] / sums.count, sums.squared[m] / sums.count)).collect();
        println!("{name:>20} {}   [{} chances]", cells.join(" "), sums.count);
    }
    let cells: Vec<String> = (0..4).map(|m| format!("{:.4} ({:.4})", all.loss[m] / all.count, all.squared[m] / all.count)).collect();
    println!("{:>20} {}", "all", cells.join(" "));
}
