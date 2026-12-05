use super::*;
use crate::ai::datagen::STRAINS;
use crate::ai::points_formula::count;
use crate::ai::tricks::{Declarer, Knowledge};
use crate::Seat;
use rayon::prelude::*;

#[test]
fn the_two_parts_make_the_whole_count() {
    let hands: [Cards; 4] = [
        "S AK52 H QJ93 D 84 C 852".parse().unwrap(),
        "S QJ43 H K2 D AK75 C 643".parse().unwrap(),
        "S K H Q2 D J9876 C A98765".parse().unwrap(),
        "S 9876532 H - D QJ2 C K43".parse().unwrap(),
    ];
    for me in hands {
        for partner in hands {
            if me == partner {
                continue;
            }
            let knowledge = Knowledge::exact(me, partner);
            for strain in STRAINS {
                let whole = count(Counting::Whole, &knowledge, strain, Declarer::Me);
                assert_eq!(whole, own_points(me, strain) + partner_points(partner, strain), "{me} opposite {partner} in {strain:?}");
            }
        }
    }
    // Ten points, a doubleton diamond with four trumps, no honour unprotected,
    // and an eighth for each of the seven points of the ace and king of
    // trumps.
    let me = hands[0];
    assert_eq!(11.875, own_points(me, Some(Suit::Spades)));
    assert_eq!(11.0, partner_points(me, Some(Suit::Spades)));
    // The singleton king's 2 unprotected points and the doubleton queen's 1
    // cost ½ each.
    assert_eq!(8.5, own_points(hands[2], None));
}

#[test]
fn pair_lines_rise_with_the_tricks() {
    for (lines, width) in PAIR_SUIT {
        assert!(lines.windows(2).all(|w| w[0] < w[1]) && width > 0.0);
    }
    assert!(PAIR_NOTRUMP.0.windows(2).all(|w| w[0] < w[1]));
    assert!((pair_chance(Play::DoubleDummy, Some(8), 10, 25.3).unwrap() - 0.5).abs() < 1e-6);
    assert!(pair_chance(Play::Real, Some(8), 10, 25.3).unwrap() < 0.5);
    assert_eq!(None, pair_chance(Play::DoubleDummy, None, 10, 24.0));
    assert_eq!(None, pair_chance(Play::DoubleDummy, Some(8), 6, 24.0));
}

#[test]
fn a_natural_bid_shows_the_counts_between_its_level_and_the_next() {
    let whole = |level: usize, strain: Option<Suit>, count: f64| chance_at(Counting::Whole, Play::DoubleDummy, true, strain.map(|_| 8), level + 6, count).unwrap();
    for strain in [Some(Suit::Hearts), Some(Suit::Clubs), None] {
        let step = if strain.is_some() { 1.0 } else { 0.5 };
        for level in 1..game_tricks(strain) - 6 {
            let (least, most) = shown_band(Play::DoubleDummy, level, strain, 8).unwrap();
            assert!(least <= most, "{level} {strain:?}");
            assert!(whole(level, strain, least) >= 0.5 && whole(level, strain, least - step) < 0.5);
            assert!(whole(level + 1, strain, most) < 0.5 && whole(level + 1, strain, most + step) >= 0.5);
        }
        assert_eq!(None, shown_band(Play::DoubleDummy, game_tricks(strain) - 6, strain, 8));
    }
}

#[test]
fn partner_swaps_its_own_part_for_what_the_bidder_assumed() {
    // I invite with 3♠ having assumed 11 of partner, who holds 13 hcp and
    // four spades with a doubleton.
    let partner: Cards = "S QJ43 H K2 D AK75 C 643".parse().unwrap();
    let spades = Some(Suit::Spades);
    let next = continuation(Play::DoubleDummy, 3, spades, 8, 11.0, partner).unwrap();
    let band = shown_band(Play::DoubleDummy, 3, spades, 8).unwrap();
    assert_eq!(band, next.band);
    assert_eq!((band.0 + band.1) / 2.0 - 11.0, next.bidder_own);
    // 13, the doubleton heart with four trumps, less ½ for the king in it,
    // and ⅜ for the queen and jack of trumps.
    assert_eq!(13.875, next.own);
    assert_eq!(next.bidder_own + 13.875, next.pair_count);
    assert_eq!(pair_chance(Play::DoubleDummy, Some(8), 10, next.pair_count), Some(next.chance));
    assert_eq!(None, continuation(Play::DoubleDummy, 4, spades, 8, 11.0, partner));
}

/// The score of our side's contract at `level` in `strain`, undoubled, when
/// it takes `tricks` tricks.
fn score(strain: Option<Suit>, level: usize, tricks: usize, vulnerable: bool) -> i32 {
    let need = level + 6;
    if tricks < need {
        return -(if vulnerable { 100 } else { 50 }) * (need - tricks) as i32;
    }
    let each = match strain {
        Some(Suit::Clubs | Suit::Diamonds) => 20,
        _ => 30,
    };
    let contract = each * level as i32 + if strain.is_none() { 10 } else { 0 };
    let bonus = match (contract >= 100, vulnerable) {
        (false, _) => 50,
        (true, false) => 300,
        (true, true) => 500,
    };
    contract + each * (tricks - need) as i32 + bonus
}

/// Where `strain` is in [`STRAINS`].
fn strain_index(strain: Option<Suit>) -> usize {
    STRAINS.iter().position(|&s| s == strain).unwrap()
}

/// The IMPs for a difference in score.
fn imps(difference: i32) -> f64 {
    const EDGES: [i32; 24] = [20, 50, 90, 130, 170, 220, 270, 320, 370, 430, 500, 600, 750, 900, 1100, 1300, 1500, 1750, 2000, 2250, 2500, 3000, 3500, 4000];
    let imps = EDGES.iter().position(|&edge| difference.abs() < edge).unwrap_or(24) as f64;
    imps.copysign(f64::from(difference))
}

/// The invitations that [`score_second_natural_bid`] scores: a name, the
/// level of the invitation, and its strains.
const CASES: [(&str, usize, &[Option<Suit>]); 4] = [
    ("2 → 3 of a suit", 2, &[Some(Suit::Clubs), Some(Suit::Diamonds), Some(Suit::Hearts), Some(Suit::Spades)]),
    ("3M → 4M", 3, &[Some(Suit::Hearts), Some(Suit::Spades)]),
    ("3m → 4m", 3, &[Some(Suit::Clubs), Some(Suit::Diamonds)]),
    ("2NT → 3NT", 2, &[None]),
];

/// The fits at a suit that [`score_second_natural_bid`] scores; notrump has
/// one group, with the first of them.
const FITS: [usize; 3] = [7, 8, 9];

/// Partner's rules: its own part and the bidder's average part, by the
/// formula; the iterated pair count ([`continuation`]); the pair count known
/// exactly; always bidding on; and the best for each deal (bidding on when
/// it gains, or when it makes and gains nothing, as a part-score does).
const RULES: [&str; 5] = ["naive", "iterated", "exact", "always", "best"];

/// What [`score_second_natural_bid`] adds up for one group and
/// vulnerability: the IMPs of each rule against always passing, how often
/// each rule's call was right (to bid on when the next level makes), how
/// many invitations there were and how many of those made the next level.
#[derive(Clone, Copy, Default)]
struct Sums {
    imps: [f64; RULES.len()],
    right: [f64; RULES.len()],
    count: f64,
    made: f64,
}

impl Sums {
    fn add(&mut self, other: &Sums) {
        for r in 0..RULES.len() {
            self.imps[r] += other.imps[r];
            self.right[r] += other.right[r];
        }
        self.count += other.count;
        self.made += other.made;
    }
}

/// One deal of the data: its seed, the hands by seat, and the tricks each
/// seat takes as declarer in each strain (in the order of [`STRAINS`]).
struct Deal {
    seed: u64,
    hands: [Cards; 4],
    tricks: [[usize; 5]; 4],
}

/// An invitation: its group (a case of [`CASES`] and a fit of [`FITS`]), its
/// strain and level, the trumps, the bidder's and partner's hands, and the
/// tricks of the better declarer of the two.
struct Invitation {
    group: usize,
    strain: Option<Suit>,
    level: usize,
    fit: usize,
    bidder: Cards,
    partner: Cards,
    tricks: usize,
}

/// The invitations of `deal`: each seat in turn bids by the formula, double
/// dummy, knowing partner's part exactly, and invites when its count is in
/// the band of one of [`CASES`].
fn invitations(deal: &Deal, bands: &[Vec<Option<(f64, f64)>>]) -> Vec<Invitation> {
    let mut out = Vec::new();
    for x in 0..4 {
        let y = (x + 2) % 4;
        let (bidder, partner) = (deal.hands[x], deal.hands[y]);
        for (c, &(_, level, strains)) in CASES.iter().enumerate() {
            for &strain in strains {
                let fit = strain.map_or(FITS[0], |trumps| bidder.in_suit(trumps).len() + partner.in_suit(trumps).len());
                let Some(f) = FITS.iter().position(|&f| f == fit) else {
                    continue;
                };
                let group = c * FITS.len() + f;
                let Some((least, most)) = bands[group][strain_index(strain)] else {
                    continue;
                };
                let count = own_points(bidder, strain) + partner_points(partner, strain);
                if count < least || count > most {
                    continue;
                }
                let s = strain_index(strain);
                let tricks = deal.tricks[x][s].max(deal.tricks[y][s]);
                out.push(Invitation { group, strain, level, fit, bidder, partner, tricks });
            }
        }
    }
    out
}

/// Scores partner's decision after the bidder's invitation by the points
/// formula, on the test deals (seed 0 mod 5) of `TRICKS_DATA`, double dummy
/// with the tricks of the better declarer of the two: invitations at the two
/// and three levels of a suit with 7, 8 or 9 trumps and at 2NT, made when the
/// bidder's count (with partner's part known exactly) is in the band that the
/// bid shows ([`shown_band`]).  For each of [`RULES`], the IMPs per
/// invitation against always passing, and how often its call was right, not
/// vulnerable (bidding a game at 45%) and vulnerable (at 37%), and a
/// part-score at 50%.  The naive rule's average part of the bidder's is
/// taken from the training deals (seed 2 to 4 mod 5).
#[test]
#[ignore = "reads the data for a minute"]
fn score_second_natural_bid() {
    let deals: Vec<Deal> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .par_bridge()
        .map(|line| {
            let record: serde_json::Value = serde_json::from_str(&line).unwrap();
            let seats = [Seat::South, Seat::West, Seat::North, Seat::East];
            Deal {
                seed: record["seed"].as_u64().unwrap(),
                hands: seats.map(|seat| record["hands"][seat.name()].as_str().unwrap().parse().unwrap()),
                tricks: seats.map(|seat| std::array::from_fn(|s| record["tricks"][seat.name()][s].as_u64().unwrap() as usize)),
            }
        })
        .collect();
    let groups = CASES.len() * FITS.len();
    // The bands, by group and strain (clubs to spades, then notrump).
    let bands: Vec<Vec<Option<(f64, f64)>>> = (0..groups)
        .map(|group| {
            let (_, level, _) = CASES[group / FITS.len()];
            let fit = FITS[group % FITS.len()];
            STRAINS.iter().map(|&strain| shown_band(Play::DoubleDummy, level, strain, fit)).collect()
        })
        .collect();
    // The bidder's average part, as partner sees it, from the training deals.
    let parts = deals
        .par_iter()
        .filter(|deal| deal.seed % 5 >= 2)
        .fold(
            || vec![(0.0, 0.0); groups],
            |mut parts, deal| {
                for invitation in invitations(deal, &bands) {
                    let part = &mut parts[invitation.group];
                    part.0 += partner_points(invitation.bidder, invitation.strain);
                    part.1 += 1.0;
                }
                parts
            },
        )
        .reduce(|| vec![(0.0, 0.0); groups], |a, b| a.iter().zip(&b).map(|(a, b)| (a.0 + b.0, a.1 + b.1)).collect());
    let average: Vec<f64> = parts.iter().map(|&(sum, n)| sum / n).collect();
    let sums = deals
        .par_iter()
        .filter(|deal| deal.seed % 5 == 0)
        .fold(
            || vec![[Sums::default(); 2]; groups],
            |mut sums, deal| {
                for invitation in invitations(deal, &bands) {
                    let Invitation { group, strain, level, fit, bidder, partner, tricks } = invitation;
                    let fit_or_not = strain.map(|_| fit);
                    let next = level + 7;
                    let made = tricks >= next;
                    let naive = chance_at(Counting::Whole, Play::DoubleDummy, true, fit_or_not, next, own_points(partner, strain) + average[group]).unwrap();
                    let iterated = continuation(Play::DoubleDummy, level, strain, fit, partner_points(partner, strain), partner).unwrap().chance;
                    let exact = pair_chance(Play::DoubleDummy, fit_or_not, next, own_points(bidder, strain) + own_points(partner, strain)).unwrap();
                    for (v, sums) in sums[group].iter_mut().enumerate() {
                        let vulnerable = v == 1;
                        let gain = imps(score(strain, level + 1, tricks, vulnerable) - score(strain, level, tricks, vulnerable));
                        let cut = match (next == game_tricks(strain), vulnerable) {
                            (false, _) => 0.5,
                            (true, false) => 0.45,
                            (true, true) => 0.37,
                        };
                        let bids = [naive >= cut, iterated >= cut, exact >= cut, true, gain > 0.0 || (gain == 0.0 && made)];
                        for (r, bid) in bids.into_iter().enumerate() {
                            sums.imps[r] += if bid { gain } else { 0.0 };
                            sums.right[r] += f64::from(u8::from(bid == made));
                        }
                        sums.count += 1.0;
                        sums.made += f64::from(u8::from(made));
                    }
                }
                sums
            },
        )
        .reduce(
            || vec![[Sums::default(); 2]; groups],
            |mut a, b| {
                for (a, b) in a.iter_mut().zip(&b) {
                    a[0].add(&b[0]);
                    a[1].add(&b[1]);
                }
                a
            },
        );
    println!("partner's decision after an invitation, double dummy, by the rules {RULES:?} (and never, for how often right):");
    for (group, sums) in sums.iter().enumerate() {
        if sums[0].count == 0.0 {
            continue;
        }
        let (name, level, strains) = CASES[group / FITS.len()];
        let fit = FITS[group % FITS.len()];
        let band = bands[group][strain_index(strains[0])].unwrap();
        let trumps = if strains[0].is_some() { format!(", {fit} trumps") } else { String::new() };
        println!(
            "{name}{trumps}: {} invitations at counts {} to {}, the {} level made {:.1}%; the bidder's average part {:.2}",
            sums[0].count,
            band.0,
            band.1,
            level + 1,
            100.0 * sums[0].made / sums[0].count,
            average[group]
        );
        for (sums, vulnerability) in sums.iter().zip(["not vulnerable", "vulnerable"]) {
            let imps: Vec<String> = sums.imps.iter().map(|imps| format!("{:+.2}", imps / sums.count)).collect();
            let right: Vec<String> = sums.right.iter().map(|right| format!("{:.1}%", 100.0 * right / sums.count)).collect();
            let never = 100.0 * (1.0 - sums.made / sums.count);
            println!("  {vulnerability:>14}: IMPs {}; right {} {never:.1}%", imps.join(" "), right.join(" "));
        }
    }
}
