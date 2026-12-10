//! The sheet's count ([`whole_count`]) worked straight from a seat's own hand
//! and what the calls have shown of the others, with no hands dealt for
//! partner and nothing fitted but the sheet's lines.

use super::fit::{slam_chances, slam_lines};
use super::*;
use crate::ai::datagen::{records, Record, STRAINS};
use bridge_deck::HandValuation;
use rayon::prelude::*;

/// The fewest tricks a question asks for.
pub(super) const FIRST: usize = 7;

/// Bounds on a hand.
pub(super) type Bounds = (HandValuation, HandValuation);

/// What a seat knows: its own hand, and the bounds on the others.
pub(super) struct Seen {
    pub(super) mine: HandValuation,
    pub(super) partner: Bounds,
    pub(super) left: Bounds,
    pub(super) right: Bounds,
}

/// The mean and variance of partner's high-card points.  Each hidden hand
/// has the points of any hand within what it has shown, and the mean of any
/// hand is moved until the three come to the points that I lack: so partner
/// is taken to have more when an opponent has shown few.
fn partners_points(seen: &Seen) -> (f64, f64) {
    let n = f64::from;
    let left_over = 40.0 - n(seen.mine.hcp);
    let hands = [&seen.partner, &seen.left, &seen.right];
    let ranges = hands.map(|(min, max)| {
        let hi = n(max.hcp.min(max.lhcp)).min(left_over);
        // A length point is taken as one above high cards, and short points
        // as two.
        let lo = n(min.hcp).max(n(min.lhcp) - 1.0).max(n(min.shcp) - 2.0).clamp(0.0, hi);
        (lo as u8, hi as u8)
    });
    let moments = |(lo, hi): (u8, u8), mean: f64| {
        let (mut weights, mut first, mut second) = (0.0, 0.0, 0.0);
        for points in lo..=hi {
            let weight = (-(n(points) - mean).powi(2) / 32.0).exp();
            (weights, first, second) = (weights + weight, first + weight * n(points), second + weight * n(points) * n(points));
        }
        if weights > 1e-12 {
            (first / weights, (second / weights - (first / weights).powi(2)).max(0.0))
        } else {
            (n(lo), 0.0)
        }
    };
    let (mut low, mut high) = (-20.0, 40.0);
    for _ in 0..20 {
        let mean = (low + high) / 2.0;
        if ranges.iter().map(|&r| moments(r, mean).0).sum::<f64>() > left_over {
            high = mean;
        } else {
            low = mean;
        }
    }
    moments(ranges[0], (low + high) / 2.0)
}

/// One partner trump length that the limits allow: its chance, the declaring
/// side's trumps, and the mean and variance of the count then.
struct Case {
    chance: f64,
    fit: Option<usize>,
    mean: f64,
    variance: f64,
}

/// The sheet's own count ([`whole_count`]) worked from the limits: what it
/// comes to on average, and how far it may be from that.  Nothing is fitted.
/// Partner's lengths are those of the unseen cards dealt to fit the limits,
/// and each unseen honour is partner's as partner's points and aces make
/// likely.
fn expected(seen: &Seen, strain: Option<Suit>, ours: bool, weights: &[[f64; PARTS]; 4], player: Option<f64>) -> Vec<Case> {
    let (mine, (min, max), left, right) = (&seen.mine, &seen.partner, &seen.left, &seen.right);
    let n = f64::from;
    let own = n(mine.hcp);
    let (theirs_mean, theirs_var) = partners_points(seen);
    let base = if ours { own + theirs_mean } else { 40.0 - own - theirs_mean };
    // What my own hand adds: the parts that partner's hand has no say in.
    let weight = weights[kind(strain.is_none(), ours)];
    let w = |part: Part| weight[part as usize];
    let unprotected: u8 = Suit::ALL.into_iter().filter(|&s| !(ours && Some(s) == strain)).map(|s| mine.unprotected_in_suit[s]).sum();
    let mut known = base + w(Part::Unprotected) * n(unprotected);
    let Some(trumps) = strain else {
        return vec![Case { chance: 1.0, fit: None, mean: known, variance: theirs_var }];
    };
    known += w(Part::TrumpHonours) * n(mine.hcp_in_suit[trumps]);

    // The lengths that partner may have, each way weighted by how many hands
    // have it.
    // The cards of each suit that I lack, and those of them that an opponent
    // has not shown.
    let unseen = Suit::ALL.map(|s| 13 - mine.length[s]);
    let free = Suit::ALL.map(|s| (13 - mine.length[s]).saturating_sub(left.0.length[s] + right.0.length[s]));
    let bounds = Suit::ALL.map(|s| {
        let hi = max.length[s].min(free[s as usize]);
        (min.length[s].min(hi), hi)
    });
    let choose = |n: u8, k: u8| (0..k).fold(1.0, |c, i| c * f64::from(n - i) / f64::from(i + 1));
    let t = trumps as usize;
    // joint[k][s][j]: the weight of partner having k trumps and j cards of s.
    let mut joint = [[[0.0; 14]; 4]; 14];
    let mut total = [0.0; 14];
    for a in bounds[0].0..=bounds[0].1 {
        for b in bounds[1].0..=bounds[1].1 {
            for c in bounds[2].0..=bounds[2].1 {
                let Some(d) = 13u8.checked_sub(a + b + c) else { continue };
                if d < bounds[3].0 || d > bounds[3].1 {
                    continue;
                }
                let lengths = [a, b, c, d];
                let ways: f64 = (0..4).map(|s| choose(free[s], lengths[s])).product();
                let k = usize::from(lengths[t]);
                total[k] += ways;
                for s in 0..4 {
                    joint[k][s][usize::from(lengths[s])] += ways;
                }
            }
        }
    }
    let all: f64 = total.iter().sum();

    // How much likelier than any unseen card partner is to hold an unseen
    // card of a suit, by its rank: 1 is a third of the time.
    let rich = 3.0 * theirs_mean / (40.0 - own).max(1.0);
    let keys = (min.keycards[trumps], max.keycards[trumps]);
    let aces = (min.aces.max(keys.0.saturating_sub(1)), max.aces.min(keys.1));
    let unseen_aces = 4 - mine.aces;
    let expected_aces = (n(unseen_aces) * rich / 3.0).clamp(n(aces.0.min(unseen_aces)), n(aces.1.min(unseen_aces).max(aces.0.min(unseen_aces))));
    let ace_rich = if unseen_aces == 0 { 0.0 } else { 3.0 * expected_aces / n(unseen_aces) };

    // The chance that partner holds the unseen honour `rank` (0 the ace) of
    // `suit`, having `length` cards of it.
    let holds = |suit: Suit, rank: usize, length: usize| -> f64 {
        let of_mine = [mine.ace_in_suit[suit], mine.king_in_suit[suit], mine.queen_in_suit[suit], mine.hcp_in_suit[suit] - 4 * mine.ace_in_suit[suit] - 3 * mine.king_in_suit[suit] - 2 * mine.queen_in_suit[suit]];
        if of_mine[rank] > 0 || length == 0 {
            return 0.0;
        }
        // A suit with few high-card points shown holds no honour above them.
        if n(max.hcp_in_suit[suit]) < n(4 - rank as u8) {
            return 0.0;
        }
        if rank == 0 && (min.ace_in_suit[suit] > 0 || min.first_round_control[suit] > 0) {
            return 1.0;
        }
        if rank == 0 && (max.ace_in_suit[suit] == 0 || max.first_round_control[suit] == 0) {
            return 0.0;
        }
        let rich = if rank == 0 { ace_rich } else { rich };
        (length as f64 / n(unseen[suit as usize]) * rich).min(1.0)
    };

    let likeliest = (0..14).max_by(|&a, &b| total[a].total_cmp(&total[b])).unwrap();
    let mut cases = Vec::new();
    for k in 0..14usize {
        if total[k] == 0.0 || (player.is_some() && k != likeliest) {
            continue;
        }
        let fit = usize::from(mine.length[trumps]) + k;
        let (mut mean, mut variance) = (known, theirs_var);
        if ours {
            mean += w(Part::PartnerTrumps) * k.saturating_sub(3) as f64;
            mean += w(Part::PartnerTrumpHonours) * (0..4).map(|r| (4 - r) as f64 * holds(trumps, r, k)).sum::<f64>();
            mean += player.unwrap_or(0.0);
            for suit in Suit::ALL.into_iter().filter(|&s| s != trumps) {
                let m = usize::from(mine.length[suit]);
                // A player adds nothing for a suit that partner has not shown
                // short, but for my honours where mine is short.
                let unshown = player.is_some() && max.length[suit] > 2;
                mean += w(Part::Short) * n(short_halves(mine.length[trumps].into(), m));
                let (mut first, mut second) = (0.0, 0.0);
                for (j, &ways) in joint[k][suit as usize].iter().enumerate() {
                    let p = ways / total[k];
                    if p == 0.0 {
                        continue;
                    }
                    if unshown {
                        break;
                    }
                    let mut value = w(Part::PartnerShort) * n(short_halves(k, j));
                    // Partner's honours that are not protected.
                    let unprotected = match j {
                        1 => 2.0 * (holds(suit, 1, j) + holds(suit, 2, j)) + holds(suit, 3, j),
                        2 => holds(suit, 1, j) + holds(suit, 2, j) + holds(suit, 3, j),
                        _ => 0.0,
                    };
                    value += w(Part::PartnerUnprotected) * unprotected;
                    // Partner's honours opposite my shortness.
                    let (ace, king_or_queen) = (holds(suit, 0, j), holds(suit, 1, j) + holds(suit, 2, j));
                    match m {
                        0 => value += w(Part::Unneeded) * (ace + king_or_queen),
                        1 => value += w(Part::Unneeded) * king_or_queen + w(Part::AceBySingleton) * ace,
                        _ => {}
                    }
                    // Mine opposite partner's.
                    let (my_ace, mine_below) = (n(mine.ace_in_suit[suit]), n(mine.king_in_suit[suit] + mine.queen_in_suit[suit]));
                    match j {
                        0 => value += w(Part::Unneeded) * (my_ace + mine_below),
                        1 => value += w(Part::Unneeded) * mine_below + w(Part::AceBySingleton) * my_ace,
                        _ => {}
                    }
                    first += p * value;
                    second += p * value * value;
                }
                mean += first;
                variance += (second - first * first).max(0.0);
            }
        } else {
            mean += w(Part::Stack) * stack(mine.length[trumps].into(), k);
        }
        cases.push(Case { chance: if player.is_some() { 1.0 } else { total[k] / all }, fit: Some(if ours { fit } else { 13 - fit.min(13) }), mean, variance });
    }
    cases
}

/// A count to weigh from limits: its weights, the line and width of each
/// contract, and whether what is not known widens it.
pub(super) struct Model<L> {
    pub(super) weights: [[f64; PARTS]; 4],
    pub(super) line: L,
    pub(super) widen: bool,
    /// Count as a player would: one trump length for partner, the likeliest,
    /// and nothing of partner's other suits but this many points in all,
    /// unless partner has shown a suit short.
    pub(super) player: Option<f64>,
}

/// The chance of `tricks` or more by the [`expected`] count: for each trump
/// length of partner's, how far its mean is past the contract's line, in
/// widths that its variance has widened.  `line` gives the line and width.
pub(super) fn expected_chance(seen: &Seen, strain: Option<Suit>, ours: bool, tricks: usize, model: &Model<impl Fn(bool, Option<usize>, usize) -> (f64, f64)>) -> f64 {
    expected(seen, strain, ours, &model.weights, model.player)
        .iter()
        .map(|case| {
            let (line, width) = (model.line)(ours, case.fit, tricks);
            let variance = if model.widen { case.variance } else { 0.0 };
            case.chance * normal((case.mean - line) / (width * width + variance).sqrt())
        })
        .sum()
}

/// A moment of the auction of `record`, as in `score_two_stage_formula`.
pub(super) fn moment(record: &Record) -> (crate::Seat, Knowledge) {
    use rand::{Rng, SeedableRng};
    let calls = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x7ac1).gen_range(0..record.auction.len() - 3);
    let seat = record.dealer + calls;
    (seat, Knowledge::new(record.system.table(), record.dealer, &record.auction[..calls], seat, record.hands[seat]))
}

pub(super) fn seen(knowledge: &Knowledge) -> Seen {
    Seen { mine: knowledge.hand.values(), partner: knowledge.partner, left: knowledge.left, right: knowledge.right }
}

/// What a model's chances come to: the log loss of the contracts to game and
/// of 12 and 13 tricks, by kind, and what deciding on game and slam by them
/// gains.
#[derive(Clone, Copy, Default)]
struct Tally {
    loss: [[(f64, f64); 4]; 2],
    imps: [(f64, f64); 2],
}

/// Scores [`expected_chance`] against the count averaged over 200 hands dealt for
/// partner to fit the same bounds, and against partner's real hand, on a
/// moment of each of `SHOWN_TEST` (5000) test deals, for every declarer,
/// strain and number of tricks from 7.
#[test]
#[ignore = "fits and deals for minutes"]
fn score_shown_count() {
    use crate::ai::knowledge::{imps, score};
    use rand::SeedableRng;
    let to_score: usize = std::env::var("SHOWN_TEST").map_or(5000, |v| v.parse().unwrap());
    let started = std::time::Instant::now();
    let records = records();
    let training: Vec<&Record> = records.iter().filter(|r| !r.is_test()).collect();
    let slam = slam_chances(&training);
    let model = Model { weights: WEIGHTS, line: slam_lines(&training), widen: true, player: None };
    const NAMES: [&str; 3] = ["sample hands", "from limits", "real hand"];
    let tallies = records
        .par_iter()
        .filter(|r| r.is_test())
        .take_any(to_score)
        .map(|record| {
            let (seat, knowledge) = moment(record);
            let seen = seen(&knowledge);
            let mut rng = rand::rngs::StdRng::seed_from_u64(record.seed ^ 0x2_57a9e);
            let partners: Vec<Knowledge> = knowledge.deals(&mut rng, 200).iter().map(|d| Knowledge::exact(knowledge.hand, d[2])).collect();
            let real = Knowledge::exact(knowledge.hand, record.hands[seat + 2]);
            let mut tallies = [Tally::default(); NAMES.len()];
            for declarer in Declarer::ALL {
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    let ours = declarer.ours();
                    let taken = usize::from(record.tricks(declarer.seat(seat))[s]);
                    let game = game_tricks(strain);
                    let formula = |partner: &Knowledge, tricks: usize| {
                        if tricks <= game {
                            chance_of_making(Counting::Whole, Play::DoubleDummy, partner, strain, declarer, tricks).unwrap()
                        } else {
                            let count = whole_count(&partner.hand.values(), &partner.partner.0, strain, ours);
                            slam(count, ours, partner.trumps(strain, declarer), tricks)
                        }
                    };
                    let chances: Vec<[f64; 3]> = (FIRST..=13)
                        .map(|tricks| {
                            let dealt = partners.iter().map(|p| formula(p, tricks)).sum::<f64>() / partners.len().max(1) as f64;
                            [dealt, expected_chance(&seen, strain, ours, tricks, &model), formula(&real, tricks)]
                        })
                        .collect();
                    if partners.is_empty() {
                        continue;
                    }
                    for (model, tally) in tallies.iter_mut().enumerate() {
                        for tricks in FIRST..=13 {
                            let high = match tricks {
                                12.. => 1,
                                t if t <= game => 0,
                                _ => continue,
                            };
                            let (p, made) = (chances[tricks - FIRST][model].clamp(1e-6, 1.0 - 1e-6), taken >= tricks);
                            let loss = &mut tally.loss[high][kind(strain.is_none(), ours)];
                            loss.0 -= if made { p.ln() } else { (1.0 - p).ln() };
                            loss.1 += 1.0;
                        }
                        if declarer == Declarer::Me {
                            // Game rather than one short of it at 45%, and a
                            // small slam rather than game at 50%.
                            let level = game - 6;
                            for (slam_decision, (tricks, bid, rest, threshold)) in [(game, level, level - 1, 0.45), (12, 6, level, 0.5)].into_iter().enumerate() {
                                let gained = if chances[tricks - FIRST][model] >= threshold {
                                    f64::from(imps(score(bid, strain, false, taken) - score(rest, strain, false, taken)))
                                } else {
                                    0.0
                                };
                                tally.imps[slam_decision].0 += gained;
                                tally.imps[slam_decision].1 += 1.0;
                            }
                        }
                    }
                }
            }
            tallies
        })
        .reduce(
            || [Tally::default(); NAMES.len()],
            |mut a, b| {
                for (a, b) in a.iter_mut().zip(b) {
                    for (a, b) in a.loss.iter_mut().flatten().zip(b.loss.iter().flatten()) {
                        *a = (a.0 + b.0, a.1 + b.1);
                    }
                    for (a, b) in a.imps.iter_mut().zip(b.imps) {
                        *a = (a.0 + b.0, a.1 + b.1);
                    }
                }
                a
            },
        );
    println!("{:>34} {}", "", NAMES.map(|n| format!("{n:>13}")).join(""));
    for (high, levels) in ["7 tricks to game", "12 and 13 tricks"].into_iter().enumerate() {
        for (k, name) in KINDS.into_iter().enumerate() {
            let cells = tallies.map(|t| format!("{:>13.4}", t.loss[high][k].0 / t.loss[high][k].1));
            println!("log loss, {levels}, {name:<22} {}", cells.join(""));
        }
    }
    for (i, name) in ["game", "small slam"].into_iter().enumerate() {
        let cells = tallies.map(|t| format!("{:>13.1}", 1000.0 * t.imps[i].0 / t.imps[i].1));
        println!("IMPs per 1000 decisions on {name:<18} {}", cells.join(""));
    }
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}

/// The count worked from limits is, on average, the count of the hands that
/// partner may hold within them.
#[test]
fn the_expected_count_is_near_the_average_of_dealt_hands() {
    use crate::ai::dealing::deal_three;
    use bridge_deck::{Card, Cards};
    use rand::{seq::SliceRandom, SeedableRng};
    let any = (HandValuation::MIN, HandValuation::MAX);
    let mut rng = rand::rngs::StdRng::seed_from_u64(1);
    let mut worst: f64 = 0.0;
    for _ in 0..40 {
        let mut deck: Vec<Card> = Cards::ALL.into_iter().collect();
        deck.shuffle(&mut rng);
        let hand = deck[..13].iter().fold(Cards::EMPTY, |hand, &card| hand + Cards::singleton(card));
        let mine = hand.values();
        let trumps = Suit::ALL.into_iter().max_by_key(|&s| mine.length[s]).unwrap();
        let (mut min, mut max) = any;
        (min.hcp, max.hcp) = (6, 12);
        min.length[trumps] = 3;
        let mut cards: Vec<Card> = (Cards::ALL - hand).into_iter().collect();
        let partners = deal_three(&mut cards, [&(min, max), &any, &any], 4000, 400_000, &mut rng);
        assert!(partners.len() > 1000);
        let dealt = partners.iter().map(|p| whole_count(&mine, p, Some(trumps), true)).sum::<f64>() / partners.len() as f64;
        let seen = Seen { mine, partner: (min, max), left: any, right: any };
        let direct: f64 = expected(&seen, Some(trumps), true, &WEIGHTS, None).iter().map(|c| c.chance * c.mean).sum();
        worst = worst.max((direct - dealt).abs());
    }
    assert!(worst < 1.0, "the counts differ by {worst:.2}");
}
