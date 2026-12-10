use super::fit::CASHED;
use super::losers::quick_losers;
use super::*;
use bridge_deck::Cards;
use display_as::{format_as, HTML};
use crate::ai::datagen::{records, Record, SEATS, STRAINS};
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
    // With four trumps a doubleton is 1½, a singleton 3 and a void 4½, each
    // less 1 for each trump fewer.
    assert_eq!([3, 5, 7, 9], [1, 2, 3, 4].map(|trumps| short_halves(trumps, 0)));
    assert_eq!([0, 2, 4, 6], [1, 2, 3, 4].map(|trumps| short_halves(trumps, 1)));
    assert_eq!([0, 0, 1, 3], [1, 2, 3, 4].map(|trumps| short_halves(trumps, 2)));
}

#[test]
fn each_part_counts_what_it_says() {
    // Spades are trumps.  I hold the king and queen of hearts opposite a
    // singleton, and partner the ace of diamonds opposite my void.
    let mine: Cards = "S AK432 H KQ32 C 5432".parse().unwrap();
    let partner: Cards = "S QJ65 H 4 D A5432 C A76".parse().unwrap();
    let amounts = amounts(&mine.values(), &partner.values(), Some(Suit::Spades), true);
    let of = |part: Part| amounts[part as usize];
    // My void with five trumps, and partner's singleton with four.
    assert_eq!((9, 6), (of(Part::Short), of(Part::PartnerShort)));
    assert_eq!(1, of(Part::PartnerTrumps));
    assert_eq!((7, 3), (of(Part::TrumpHonours), of(Part::PartnerTrumpHonours)));
    // The king and queen opposite partner's singleton, and partner's ace
    // opposite my void.
    assert_eq!((3, 0), (of(Part::Unneeded), of(Part::AceBySingleton)));
    assert_eq!((0, 0), (of(Part::Unprotected), of(Part::PartnerUnprotected)));
    // 12 and 11 high-card points, 7½ of short suits, ½ for the fourth trump,
    // 2½ for the trump honours, and 3 less for what could have been ruffed.
    assert_eq!(23.0 + 7.5 + 0.5 + 2.5 - 3.0, whole_count(&mine.values(), &partner.values(), Some(Suit::Spades), true));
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
    assert_eq!(Some(28), threshold(Play::DoubleDummy, true, Some(8), 10));
    assert_eq!(Some(29), threshold(Play::Real, true, Some(8), 10));
    assert_eq!(Some(24), threshold(Play::Real, true, None, 9));
    assert_eq!(Some(24), threshold(Play::DoubleDummy, true, None, 9));
    // The two doubletons add 3, partner's fourth trump ½ and the spade
    // honours 2½, and partner's doubleton king takes ½.
    assert_eq!(28.5, count(Counting::Whole, &knowledge, spades, Declarer::Me));
    // Against their hearts my four of our six are a stack of one, and my
    // queen and jack of them take ⅜ more.
    assert_eq!(17.0 - 1.0 - 0.375, count(Counting::Whole, &knowledge, Some(Suit::Hearts), Declarer::Left));
}

#[test]
fn the_bidder_weighs_what_the_sheet_prints() {
    let row: Vec<u8> = (-SHEET_OFFSETS..=SHEET_OFFSETS).map(percent_by_offset).collect();
    assert_eq!(vec![0, 1, 2, 4, 8, 14, 24, 36, 50, 64, 76, 86, 92, 96, 98, 99, 100], row);
    assert_eq!((0, 100), (percent_by_offset(-20), percent_by_offset(20)));
    // A count between whole points takes the chance as far between: a half
    // between 36% and 50% is 43%.
    assert!((chance_by_offset(-0.5) - 0.43).abs() < 1e-12);
    // 4M on 8 trumps in real play: the line is 28.2 + 0.5, so the threshold is 29.
    assert_eq!(Some(29), threshold(Play::Real, true, Some(8), 10));
    let chance = |points| chance_at(Counting::Whole, Play::Real, true, Some(8), 10, points).unwrap();
    assert_eq!([0.08, 0.36, 0.64], [25.0, 28.0, 30.0].map(chance));
    let me: Cards = "S AK52 H QJ93 D 84 C 852".parse().unwrap();
    let partner: Cards = "S QJ43 H K2 D AK75 C 643".parse().unwrap();
    let knowledge = Knowledge::exact(me, partner);
    let spades = Some(Suit::Spades);
    // 28½ is half a point below the threshold of 29.
    let made = chance_of_making(Counting::Whole, Play::Real, &knowledge, spades, Declarer::Me, 10).unwrap();
    assert!((made - 0.43).abs() < 1e-12, "{made}");
    assert_eq!(None, chance_of_making(Counting::Whole, Play::Real, &knowledge, spades, Declarer::Me, 11));
    // The sheet prints the same thresholds and row.
    let html = format_as!(HTML, Sheet::new()).into_string();
    assert!(html.contains("<td class=\"game\">29</td>") && html.contains("<td class=\"zero\">50%</td>"), "{html}");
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

/// Scores the points formula, by each counting and by the sheet's thresholds
/// and row of chances (double dummy), on the test deals (seed 0 mod 5) of the
/// data (`datagen::records`): every seat with partner's points and trumps
/// known exactly, every declarer and strain, and every contract from the one
/// level to game, by the log loss and the squared error of the chance of
/// making it, double dummy as the data are; and, for each level, where a
/// model's chance was above 10% and below 90%, how often its call (to make
/// when above 50%) was right.
#[test]
#[ignore = "reads the data for a minute"]
fn score_points_formula() {
    // Groups: the kinds of question, then the levels.
    let sums = records()
        .par_iter()
        .filter(|record| record.is_test())
        .map(|record| {
            let mut sums = [Sums::default(); GROUPS];
            for me in SEATS {
                let knowledge = Knowledge::exact(record.hands[me], record.hands[me + 2]);
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let taken = usize::from(record.tricks(declarer.seat(me))[s]);
                        for tricks in 7..=game_tricks(strain) {
                            let level = if strain.is_none() { 9 } else { 4 } + tricks - 7;
                            let groups = [kind(strain.is_none(), declarer.ours()), level];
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
                            add(1, curve(&WHOLE, Play::DoubleDummy, declarer.ours(), knowledge.trumps(strain, declarer), tricks, whole).unwrap());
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
    for (name, sums) in KINDS.iter().zip(&sums[..4]) {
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
/// the seat about to call, how many calls were made before it, and what
/// the seat knows then.
struct Moment {
    seat: crate::Seat,
    calls: usize,
    knowledge: Knowledge,
}

impl Moment {
    /// One moment of the auction of `record`: a call but the last three
    /// passes, chosen by the deal's seed.
    fn of(record: &Record) -> Moment {
        use rand::{Rng, SeedableRng};
        let calls = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x7ac1).gen_range(0..record.auction.len() - 3);
        let seat = record.dealer + calls;
        let knowledge = Knowledge::new(&record.system.convention(), record.dealer, &record.auction[..calls], seat, record.hands[seat]);
        Moment { seat, calls, knowledge }
    }
}

/// The log loss, the squared error and the number of a model's chances.
#[derive(Clone, Copy, Default)]
struct Loss {
    loss: f64,
    squared: f64,
    count: f64,
}

impl Loss {
    /// Adds the chance `p` of what `made` or not.
    fn chance(&mut self, p: f64, made: bool) {
        let (p, y) = (p.clamp(1e-6, 1.0 - 1e-6), f64::from(u8::from(made)));
        self.loss -= y * p.ln() + (1.0 - y) * (1.0 - p).ln();
        self.squared += (p - y).powi(2);
        self.count += 1.0;
    }

    /// The two together.
    fn add(self, other: Loss) -> Loss {
        Loss { loss: self.loss + other.loss, squared: self.squared + other.squared, count: self.count + other.count }
    }
}

/// Scores the second stage, the whole count averaged over partner's hands
/// dealt to fit the auction, on a moment of the auction of each test deal
/// (seed 0 mod 5) of the data (`datagen::records`): for every declarer and
/// strain, the chance of making each contract from the one level to game, by
/// its log loss and squared error, by whose side declares and notrump or a
/// suit. Partner's hands are dealt `TRICKS_DEALT` (200) times and replayed by
/// the robot's system on the first `TRICKS_REPLAYED` (10,000) moments, double
/// dummy as the data are; beside them, high-card points alone averaged the
/// same way, and the whole count told partner's real hand, the best that a
/// second stage could do.  The last two are those of the whole count with the
/// quick losers of each pair of hands: our contract keeps [`CASHED`] of its
/// chance when they are more than it can spare.  On `PLAY_THREADS` (6)
/// threads.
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
    let records: Vec<Record> = records().into_iter().filter(Record::is_test).take(replayed).collect();
    const NAMES: [&str; 5] = ["hcp", "whole", "whole, real hand", "with losers", "losers, real hand"];
    // The losses by model and kind of question.
    let sums: Vec<[Loss; 4]> = pool.install(|| {
        records
            .par_iter()
            .map(|record| {
                let moment = Moment::of(record);
                let mut sums = [[Loss::default(); 4]; NAMES.len()];
                let knowledge = &moment.knowledge;
                let history = &record.auction[..moment.calls];
                let mut rng = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x2_57a9e);
                let calls = [1, 2, 3].map(|k| (0..history.len()).filter(|&i| record.dealer + i == moment.seat + k).collect::<Vec<_>>());
                let replay = Replay::new(record.system.table(), history, &calls, [Cards::EMPTY; 3]);
                let deals = closest(knowledge.deals(&mut rng, dealt * OVERSAMPLE), dealt, |d| replay.calls_missed(&[d[1], d[2], d[3]]));
                let partners: Vec<Knowledge> = deals.iter().map(|d| Knowledge::exact(knowledge.hand, d[2])).collect();
                let real = Knowledge::exact(knowledge.hand, record.hands[moment.seat + 2]);
                for declarer in Declarer::ALL {
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let taken = usize::from(record.tricks(declarer.seat(moment.seat))[s]);
                        for tricks in 7..=game_tricks(strain) {
                            let formula = |counting, partner: &Knowledge| chance_of_making(counting, Play::DoubleDummy, partner, strain, declarer, tricks).unwrap();
                            let mean = |counting| partners.iter().map(|p| formula(counting, p)).sum::<f64>() / partners.len() as f64;
                            let capped = |partner: &Knowledge| {
                                let spare = 13 - quick_losers(&partner.hand.values(), &partner.partner.0, strain);
                                formula(Counting::Whole, partner) * if declarer.ours() && tricks > spare { CASHED } else { 1.0 }
                            };
                            let with_losers = partners.iter().map(capped).sum::<f64>() / partners.len() as f64;
                            let chances = [mean(Counting::Hcp), mean(Counting::Whole), formula(Counting::Whole, &real), with_losers, capped(&real)];
                            for (by_kind, p) in sums.iter_mut().zip(chances) {
                                by_kind[kind(strain.is_none(), declarer.ours())].chance(p, taken >= tricks);
                            }
                        }
                    }
                }
                sums.to_vec()
            })
            .reduce(|| vec![[Loss::default(); 4]; NAMES.len()], |a, b| a.iter().zip(&b).map(|(a, b)| std::array::from_fn(|k| a[k].add(b[k]))).collect())
    });
    println!("{} test moments, partner's hands dealt {dealt} times and replayed, in {:.0} s", records.len(), started.elapsed().as_secs_f64());
    println!("log loss (squared error) of the chance of making each contract from the one level to game, double dummy, a chance:");
    println!("{:>20} {}", "", NAMES.map(|n| format!("{n:>17}")).join(""));
    for (k, name) in KINDS.iter().chain(&["all"]).enumerate() {
        let cells: Vec<String> = sums
            .iter()
            .map(|by_kind| {
                let s = if k == 4 { by_kind.iter().fold(Loss::default(), |a, &b| a.add(b)) } else { by_kind[k] };
                format!("{:>8.4} ({:.4})", s.loss / s.count, s.squared / s.count)
            })
            .collect();
        println!("{name:>20} {}", cells.join(" "));
    }
}
