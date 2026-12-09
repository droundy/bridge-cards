//! New parts for the count of a suit that our side declares, each weighed by
//! what it adds to the fit and to the chances it gives held-out slam deals.
//!
//! The parts are counted from both hands, which a player cannot see, but
//! which the judgement can: it counts each of partner's hands that it deals
//! and averages their chances.

use super::*;
use bridge_deck::{Cards, HandValuation};

/// Where the new amounts are among a question's [`AMOUNTS`], after the
/// formula's [`Part`]s.
///
/// The A, K, Q and J opposite the other hand's singleton in a side suit
/// (either hand's), then the same opposite a void.
const OPPOSITE: usize = 5;
/// Partner's short points, as [`whole_short_points`] counts the seat's.
const PARTNER_SHORT: usize = 13;
/// Whether our side holds the A, K, Q and J of trumps.
const TRUMP_CARDS: usize = 14;
/// The high-card points that the other hand could have ruffed anyway: the K,
/// Q and J opposite a singleton or a void, and the ace opposite a void.
const UNNEEDED: usize = 18;
/// [`UNNEEDED`], but a queen only opposite a void.
const UNNEEDED_NOT_QUEEN: usize = 19;
/// How many of the A, K and Q of trumps our side holds.
const TOP_TRUMPS: usize = 20;
/// Partner's high-card points in trumps, as [`Part::TrumpHonours`] counts the
/// seat's.
const PARTNER_TRUMP_POINTS: usize = 21;
/// How many cards the other hand could have ruffed anyway: the K and Q
/// opposite a singleton or a void, and the ace opposite a void.
const UNNEEDED_CARDS: usize = 22;
/// Both hands' high-card points in trumps.
const PAIR_TRUMP_POINTS: usize = 23;
/// Partner's high cards that are not protected, as [`Part::Unprotected`]
/// counts the seat's.
const PARTNER_UNPROTECTED: usize = 24;
/// Both hands' high cards that are not protected.
const PAIR_UNPROTECTED: usize = 25;

/// Which of the A, K, Q and J of `suit` the hand holds.
fn honours(hand: &HandValuation, suit: Suit) -> [bool; 4] {
    let (ace, king, queen) = (hand.ace_in_suit[suit], hand.king_in_suit[suit], hand.queen_in_suit[suit]);
    let jack = hand.hcp_in_suit[suit] - 4 * ace - 3 * king - 2 * queen;
    [ace == 1, king == 1, queen == 1, jack == 1]
}

/// Every amount of a suit that our side declares with `trumps` trumps.
fn amounts_at(mine: &HandValuation, partner: &HandValuation, trumps: Suit) -> [u8; AMOUNTS] {
    let mut all = [0; AMOUNTS];
    all[..5].copy_from_slice(&amounts(mine, partner, Some(trumps), true));
    for suit in Suit::ALL.into_iter().filter(|&s| s != trumps) {
        for (hand, other) in [(mine, partner), (partner, mine)] {
            let void = match other.length[suit] {
                0 => true,
                1 => false,
                _ => continue,
            };
            for (card, held) in honours(hand, suit).into_iter().enumerate() {
                if !held {
                    continue;
                }
                all[OPPOSITE + 4 * usize::from(void) + card] += 1;
                if card == 1 || card == 2 || (card == 0 && void) {
                    all[UNNEEDED_CARDS] += 1;
                }
                let points = 4 - card as u8;
                if card > 0 || void {
                    all[UNNEEDED] += points;
                    if card != 2 || void {
                        all[UNNEEDED_NOT_QUEEN] += points;
                    }
                }
            }
        }
        all[PARTNER_SHORT] += whole_short_points(usize::from(partner.length[trumps]), usize::from(partner.length[suit])) as u8;
    }
    let (a, b) = (honours(mine, trumps), honours(partner, trumps));
    for card in 0..4 {
        all[TRUMP_CARDS + card] = u8::from(a[card] || b[card]);
    }
    all[TOP_TRUMPS] = all[TRUMP_CARDS..TRUMP_CARDS + 3].iter().sum();
    all[PARTNER_TRUMP_POINTS] = partner.hcp_in_suit[trumps];
    all[PAIR_TRUMP_POINTS] = mine.hcp_in_suit[trumps] + partner.hcp_in_suit[trumps];
    all[PARTNER_UNPROTECTED] = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| partner.unprotected_in_suit[s]).sum();
    all[PAIR_UNPROTECTED] = all[Part::Unprotected as usize] + all[PARTNER_UNPROTECTED];
    all
}

/// The questions of `record` about the suits that our side declares, to 13
/// tricks, with the amounts that `of` gives the seat's hand, partner's and
/// the trumps.  A fit of these alone gives those columns what a fit of every
/// question would, since no other column has their lines, widths or weights.
fn questions_by(of: &dyn Fn(&HandValuation, &HandValuation, Suit) -> [u8; AMOUNTS], record: &Record, question: &mut dyn FnMut(Key, bool)) {
    for me in SEATS {
        let Some(solved) = record.solved(me) else { continue };
        let (mine, partner) = (record.hands[me].values(), record.hands[me + 2].values());
        let base = (8.0 * points(&mine, &partner, true)) as i16;
        for (s, strain) in STRAINS.into_iter().enumerate() {
            let Some(trumps) = strain else { continue };
            let fit = usize::from(mine.length[trumps] + partner.length[trumps]);
            let amounts = of(&mine, &partner, trumps);
            let taken = usize::from(solved[s]);
            for level in 0..LEVELS {
                question(Key { column: column(true, Some(fit)) as u8, level: level as u8, base, amounts }, taken >= level + FEWEST_TRICKS);
            }
        }
    }
}

/// [`questions_by`] with the amounts of [`amounts_at`] that `used` names.
fn questions(used: &[usize], record: &Record, question: &mut dyn FnMut(Key, bool)) {
    let kept = |mine: &HandValuation, partner: &HandValuation, trumps: Suit| {
        let all = amounts_at(mine, partner, trumps);
        let mut kept = [0; AMOUNTS];
        for &i in used {
            kept[i] = all[i];
        }
        kept
    };
    questions_by(&kept, record, question);
}

/// The log loss a question of `fitted` on the questions of `groups` at the
/// levels that `at` takes.
fn loss_at(fitted: &Fitted, groups: &[Group], at: impl Fn(usize) -> bool) -> f64 {
    let some: Vec<Group> = groups.iter().filter(|g| at(usize::from(g.key.level) + FEWEST_TRICKS)).copied().collect();
    -fitted.log_likelihood(&some) / some.iter().map(|g| g.count).sum::<f64>()
}

/// The name of the model that has every new part that is worth having.
const PROPOSED: &str = "proposed: one unprotected weight";

/// Prints what `fitted` says of the held-out deals of `scored`: the widths
/// that its columns would have if their lines and widths were fitted to those
/// deals, and how often 12 and 13 tricks were made by the chance it gave.
fn held_out(fitted: &Fitted, scored: &[Group]) {
    let on_held = fit(scored, fitted.clone(), FIXED);
    let widths: Vec<String> = (6..=10).map(|fit| format!("{:.2}", on_held.table.column(true, Some(fit)).1)).collect();
    println!("    widths fitted to the held-out deals {}", widths.join(" "));
    let edges = [0.0, 0.02, 0.1, 0.25, 0.5, 0.75, 0.9, 0.98, 1.0001];
    for tricks in [12, 13] {
        let mut bins = [(0.0, 0.0, 0.0); 8];
        for g in scored.iter().filter(|g| usize::from(g.key.level) + FEWEST_TRICKS == tricks) {
            let (count, line, width) = fitted.count(&g.key);
            let p = normal((count - line) / width);
            let bin = &mut bins[edges.windows(2).position(|e| p >= e[0] && p < e[1]).unwrap()];
            *bin = (bin.0 + g.count * p, bin.1 + g.count, bin.2 + g.made);
        }
        let written: Vec<String> = bins.iter().filter(|b| b.1 > 0.0).map(|(p, n, made)| format!("{:.0}→{:.0} ({n:.0})", 100.0 * p / n, 100.0 * made / n)).collect();
        println!("    {tricks} tricks, predicted→made %: {}", written.join(", "));
    }
}

/// A model of the count: its name, and the amounts that it weighs.
struct Model {
    name: &'static str,
    used: Vec<usize>,
}

/// Fits the count of our suits to the unbiased deals (`UNBIASED_DATA`, or the
/// published data) with the formula's parts and then with each new part, all
/// weights free, and prints the weights, what each model gains over the
/// formula's parts on the deals it is fitted to, and what it gains on the
/// held-out slam deals of `SLAM_DATA`, at all numbers of tricks and at 10, 12
/// and 13.  A gain is in thousandths of log loss a question, and positive is
/// better.  The fitted deals are many for the few weights and lines, so what
/// they gain is nearly what held-out deals like them would.
#[test]
#[ignore = "prints the fit"]
fn fit_new_parts() {
    let started = std::time::Instant::now();
    let unbiased = match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    };
    let held = records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data, as in target/slam-data/slam-*.jsonl"));
    let (unbiased, held): (Vec<&Record>, Vec<&Record>) = (unbiased.iter().collect(), held.iter().collect());
    println!("{} unbiased deals, {} held-out slam deals", unbiased.len(), held.len());

    let old = [Part::Short, Part::PartnerTrumps, Part::Unprotected, Part::TrumpHonours].map(|p| p as usize);
    let with = |name, new: &[usize], without: &[Part]| Model {
        name,
        used: old.iter().copied().filter(|&i| !without.iter().any(|&p| p as usize == i)).chain(new.iter().copied()).collect(),
    };
    let opposite: Vec<usize> = (OPPOSITE..OPPOSITE + 8).collect();
    let trump_cards: Vec<usize> = (TRUMP_CARDS..TRUMP_CARDS + 4).collect();
    // The seat's points in trumps are in both hands' together.
    let simple = |name, new: &[usize], without: &[Part]| with(name, new, &[without, &[Part::TrumpHonours]].concat());
    let best = [PARTNER_SHORT, PAIR_TRUMP_POINTS, UNNEEDED_CARDS, OPPOSITE];
    let models = [
        with("the formula's parts", &[], &[]),
        with("each honour opposite shortness", &opposite, &[]),
        with("unneeded points", &[UNNEEDED], &[]),
        with("unneeded, queen only by a void", &[UNNEEDED_NOT_QUEEN], &[]),
        with("unneeded cards", &[UNNEEDED_CARDS], &[]),
        with("partner's short points", &[PARTNER_SHORT], &[]),
        with("  and not partner's trumps", &[PARTNER_SHORT], &[Part::PartnerTrumps]),
        with("each trump honour", &trump_cards, &[]),
        with("A, K, Q of trumps held", &[TOP_TRUMPS], &[]),
        with("partner's points in trumps", &[PARTNER_TRUMP_POINTS], &[]),
        simple("both hands' points in trumps", &[PAIR_TRUMP_POINTS], &[]),
        with("partner's unprotected", &[PARTNER_UNPROTECTED], &[]),
        with("everything, each card free", &[opposite.as_slice(), &[PARTNER_SHORT, PARTNER_UNPROTECTED], &trump_cards].concat(), &[]),
        simple("p.short, pair trumps", &best[..2], &[]),
        simple("  + unneeded cards", &best[..3], &[]),
        simple("  + ace by a singleton", &best, &[]),
        simple("  + partner's unprotected", &[&best[..], &[PARTNER_UNPROTECTED]].concat(), &[]),
        simple("  all, without partner's trumps", &best, &[Part::PartnerTrumps]),
        simple("  all, without the seat's unprotected", &best, &[Part::Unprotected]),
        simple(PROPOSED, &[&best[..], &[PAIR_UNPROTECTED]].concat(), &[Part::Unprotected]),
    ];
    const NAMES: [&str; AMOUNTS] = [
        "short", "p.trumps", "unprotected", "stack", "trump pts", "A/1", "K/1", "Q/1", "J/1", "A/void", "K/void", "Q/void", "J/void", "p.short", "trump A", "trump K", "trump Q", "trump J", "unneeded",
        "unneeded-Q", "top trumps", "p.trump pts", "unneeded cards", "pair trump pts", "p.unprotected", "both unprotected",
    ];
    let mut base: Option<[f64; 5]> = None;
    for model in &models {
        let ask = |record: &Record, question: &mut dyn FnMut(Key, bool)| questions(&model.used, record, question);
        let fitted_to = grouped(&unbiased, &ask);
        let mut free = FIXED;
        for &i in &model.used {
            free[0][i] = true;
        }
        let fitted = fit(&fitted_to, Fitted::new(&FitTable::from(&WHOLE), padded(WEIGHTS)), free);
        let scored = grouped(&held, &ask);
        let losses = [
            fitted.loss(),
            loss_at(&fitted, &scored, |_| true),
            loss_at(&fitted, &scored, |t| t == 10),
            loss_at(&fitted, &scored, |t| t == 12),
            loss_at(&fitted, &scored, |t| t == 13),
        ];
        let base = *base.get_or_insert(losses);
        let gains: Vec<f64> = base.iter().zip(&losses).map(|(b, l)| 1000.0 * (b - l)).collect();
        println!("{:<36} fit {:.5} ({:+6.2})  held {:.5} ({:+6.2})  10: {:+6.2}  12: {:+6.2}  13: {:+6.2}", model.name, losses[0], gains[0], losses[1], gains[1], gains[2], gains[3], gains[4]);
        let weights: Vec<String> = model.used.iter().map(|&i| format!("{} {:+.2}", NAMES[i], fitted.weights[0][i])).collect();
        let widths: Vec<String> = (6..=10).map(|fit| format!("{:.2}", fitted.table.column(true, Some(fit)).1)).collect();
        println!("    {}  | widths {}", weights.join(", "), widths.join(" "));
        if model.name == models[0].name || model.name == PROPOSED {
            held_out(&fitted, &scored);
        }
    }
    println!("in {:.0} s", started.elapsed().as_secs_f64());
}

/// Some amounts, each with its weight.
type Weights = Vec<(usize, f64)>;

/// What rounding the weights costs: each set of weights below is held as it
/// is while the lines and widths are fitted, and the gains are over the
/// formula's weights as it has them now, as [`fit_new_parts`] gives gains.
#[test]
#[ignore = "prints the fit"]
fn fit_rounded_parts() {
    let unbiased = match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    };
    let held = records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data"));
    let (unbiased, held): (Vec<&Record>, Vec<&Record>) = (unbiased.iter().collect(), held.iter().collect());
    let (short, ptrumps, mine_unp, trumps) = (Part::Short as usize, Part::PartnerTrumps as usize, Part::Unprotected as usize, Part::TrumpHonours as usize);
    // The weights of a count with both hands' parts, in the order: the seat's
    // short points, partner's, partner's trumps, both trump points, unneeded
    // cards, the ace by a singleton, unprotected points.
    let both = |w: [f64; 7]| -> Weights { [short, PARTNER_SHORT, ptrumps, PAIR_TRUMP_POINTS, UNNEEDED_CARDS, OPPOSITE, PAIR_UNPROTECTED].into_iter().zip(w).collect() };
    // Of the seat's own hand and partner's trumps, as a player counts when
    // partner has shown no more.
    let own = |w: [f64; 4]| -> Weights { [short, ptrumps, mine_unp, trumps].into_iter().zip(w).collect() };
    let models: [(&str, Weights, bool); 9] = [
        ("own: the formula's weights now", own([1.0, 1.0, -0.5, 0.125]), false),
        ("own: free", own([1.42, 1.59, -0.47, 0.18]), true),
        ("own: 1½ 1½ −½ ¼", own([1.5, 1.5, -0.5, 0.25]), false),
        ("own: 1½ 1½ −½ 0", own([1.5, 1.5, -0.5, 0.0]), false),
        ("both: free", both([1.72, 1.30, 0.55, 0.28, -0.77, 0.63, -0.58]), true),
        ("both: quarters", both([1.75, 1.25, 0.5, 0.25, -0.75, 0.75, -0.5]), false),
        ("both: 1½ 1½ ½ ¼ −1 ½ −½", both([1.5, 1.5, 0.5, 0.25, -1.0, 0.5, -0.5]), false),
        ("both: 1½ 1 1 ¼ −1 ½ −½", both([1.5, 1.0, 1.0, 0.25, -1.0, 0.5, -0.5]), false),
        ("both: 1 1 1 ¼ −½ ½ −½", both([1.0, 1.0, 1.0, 0.25, -0.5, 0.5, -0.5]), false),
    ];
    let mut base: Option<(f64, f64)> = None;
    for (name, weights, free_them) in &models {
        let used: Vec<usize> = weights.iter().map(|w| w.0).collect();
        let ask = |record: &Record, question: &mut dyn FnMut(Key, bool)| questions(&used, record, question);
        let (mut at, mut free) = (padded(WEIGHTS), FIXED);
        for &(i, w) in weights {
            at[0][i] = w;
            free[0][i] = *free_them;
        }
        let fitted = fit(&grouped(&unbiased, &ask), Fitted::new(&FitTable::from(&WHOLE), at), free);
        let losses = (fitted.loss(), loss_at(&fitted, &grouped(&held, &ask), |_| true));
        let base = *base.get_or_insert(losses);
        println!("{name:<34} fit {:+6.2}  held {:+6.2}", 1000.0 * (base.0 - losses.0), 1000.0 * (base.1 - losses.1));
        if *free_them {
            let written: Vec<String> = used.iter().map(|&i| format!("{:+.2}", fitted.weights[0][i])).collect();
            println!("    {}", written.join(" "));
        }
    }
}

/// The values of a doubleton, a singleton and a void.
type Shapes = [f64; 3];

/// Where [`short_amounts`] has its amounts.  The short suits by shape (a
/// doubleton, a singleton, a void) for each number of the hand's trumps: 4
/// or more, 3, 2, and 1 or none.
const SHAPES: usize = 0;
/// The short points of a [`Shapes`], in quarters.
const SCHEME: usize = 12;
/// Then partner's trumps beyond three, unprotected points, trump points,
/// unneeded cards and the ace opposite a singleton.
const OTHERS: usize = 13;

/// The amounts for weighing short suits: those of the seat's hand alone, or
/// of `both` hands, with the other parts of the same count.  A short suit is
/// worth its value in `scheme` less 1 for each of that hand's trumps fewer
/// than 4, never below 0.
fn short_amounts(mine: &HandValuation, partner: &HandValuation, trumps: Suit, both: bool, scheme: Option<Shapes>) -> [u8; AMOUNTS] {
    let all = amounts_at(mine, partner, trumps);
    let mut out = [0; AMOUNTS];
    let mut quarters = 0.0;
    for hand in [Some(mine), both.then_some(partner)].into_iter().flatten() {
        let held = hand.length[trumps];
        for suit in Suit::ALL.into_iter().filter(|&s| s != trumps) {
            let shape = match hand.length[suit] {
                0..=2 => 2 - usize::from(hand.length[suit]),
                _ => continue,
            };
            match scheme {
                Some(values) => quarters += 4.0 * (values[shape] - f64::from(4u8.saturating_sub(held))).max(0.0),
                None => out[SHAPES + 3 * usize::from(4 - held.clamp(1, 4)) + shape] += 1,
            }
        }
    }
    out[SCHEME] = quarters.round() as u8;
    let others = if both {
        [Part::PartnerTrumps as usize, PAIR_UNPROTECTED, PAIR_TRUMP_POINTS, UNNEEDED_CARDS, OPPOSITE].map(|i| all[i])
    } else {
        [all[Part::PartnerTrumps as usize], all[Part::Unprotected as usize], all[Part::TrumpHonours as usize], 0, 0]
    };
    out[OTHERS..OTHERS + 5].copy_from_slice(&others);
    out
}

/// What a doubleton, a singleton and a void are worth: fitted each by
/// themselves, and in the schemes that players count by, as they are and with
/// the best multiplier of them.  Every other weight is free throughout, and
/// the gains are over 1, 2 and 3.
#[test]
#[ignore = "prints the fit"]
fn fit_short_values() {
    let unbiased = match std::env::var("UNBIASED_DATA") {
        Ok(paths) => records_in(&paths),
        Err(_) => published_records(),
    };
    let held = records_in(&std::env::var("SLAM_DATA").expect("SLAM_DATA names the slam data"));
    let (unbiased, held): (Vec<&Record>, Vec<&Record>) = (unbiased.iter().collect(), held.iter().collect());
    println!("{} unbiased deals, {} held-out slam deals", unbiased.len(), held.len());
    let schemes: [(&str, Shapes); 7] = [("1/2/3", [1.0, 2.0, 3.0]), ("1½/3/4½", [1.5, 3.0, 4.5]), ("1½/3/5", [1.5, 3.0, 5.0]), ("1/3/4", [1.0, 3.0, 4.0]), ("1/2/4", [1.0, 2.0, 4.0]), ("1/3/5", [1.0, 3.0, 5.0]), ("1/2/5", [1.0, 2.0, 5.0])];
    for both in [false, true] {
        println!("{}", if both { "both hands' short suits, with every new part" } else { "the seat's short suits alone, partner having shown nothing" });
        // Fits `scheme` (or each shape), its multiplier free or 1.
        let run = |scheme: Option<Shapes>, multiplier_free: bool| {
            let of = |mine: &HandValuation, partner: &HandValuation, trumps: Suit| short_amounts(mine, partner, trumps, both, scheme);
            let ask = |record: &Record, question: &mut dyn FnMut(Key, bool)| questions_by(&of, record, question);
            let (mut at, mut free) = (FIXED.map(|k| k.map(|_| 0.0)), FIXED);
            at[0][SCHEME] = 0.25;
            free[0][OTHERS..OTHERS + if both { 5 } else { 3 }].fill(true);
            if scheme.is_some() {
                free[0][SCHEME] = multiplier_free;
            } else {
                free[0][SHAPES..SHAPES + 12].fill(true);
            }
            let fitted = fit(&grouped(&unbiased, &ask), Fitted::new(&FitTable::from(&WHOLE), at), free);
            let losses = (fitted.loss(), loss_at(&fitted, &grouped(&held, &ask), |_| true));
            (losses, fitted)
        };
        let (base, _) = run(Some(schemes[0].1), false);
        let gain = |l: (f64, f64)| format!("{:+6.2} {:+6.2}", 1000.0 * (base.0 - l.0), 1000.0 * (base.1 - l.1));
        println!("  {:<9} {:>15}   {:>15}", "", "as it is", "best multiple");
        for (name, values) in schemes {
            let (plain, _) = run(Some(values), false);
            let (best, fitted) = run(Some(values), true);
            println!("  {name:<9} {:>15}   {:>15} at ×{:.2}", gain(plain), gain(best), 4.0 * fitted.weights[0][SCHEME]);
        }
        let (each, fitted) = run(None, false);
        println!("  each free {:>15}", gain(each));
        for (row, trumps) in ["4+ trumps", "3 trumps", "2 trumps", "0-1 trumps"].into_iter().enumerate() {
            let w: Vec<String> = (0..3).map(|shape| format!("{:+.2}", fitted.weights[0][SHAPES + 3 * row + shape])).collect();
            println!("    {trumps:<10} doubleton, singleton, void: {}", w.join(", "));
        }
    }
}

#[test]
fn the_new_parts_count_both_hands() {
    // Spades are trumps.  I hold the king and queen of hearts opposite a
    // singleton, and partner the ace of diamonds opposite my void.
    let mine: Cards = "♠AK432 ♥KQ32 ♣5432".parse().unwrap();
    let partner: Cards = "♠QJ65 ♥4 ♦A5432 ♣A76".parse().unwrap();
    let all = amounts_at(&mine.values(), &partner.values(), Suit::Spades);
    assert_eq!(all[OPPOSITE..OPPOSITE + 8], [0, 1, 1, 0, 1, 0, 0, 0]);
    assert_eq!(all[UNNEEDED], 9);
    assert_eq!(all[UNNEEDED_NOT_QUEEN], 7);
    assert_eq!(all[PARTNER_SHORT], 2);
    assert_eq!(all[TRUMP_CARDS..TRUMP_CARDS + 4], [1, 1, 1, 1]);
    assert_eq!(all[TOP_TRUMPS], 3);
    assert_eq!(all[PARTNER_TRUMP_POINTS], 3);
    assert_eq!(all[UNNEEDED_CARDS], 3);
    assert_eq!(all[PAIR_TRUMP_POINTS], 10);
    assert_eq!(all[PARTNER_UNPROTECTED], 0);
    assert_eq!(all[PAIR_UNPROTECTED], all[Part::Unprotected as usize]);
}
