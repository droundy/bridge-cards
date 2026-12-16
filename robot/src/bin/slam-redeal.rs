//! slam-redeal --data FILE --out FILE [--sides 2000] [--redeals 20] [--threads 8] [--min-combined 25] [--seed 1]
//!
//! The chance of slam given both of a side's hands, for the ceiling of the
//! slam conventions (`robot/slam-convention-plan.md`): for a sample of the
//! sides of the deals of `--data` whose hands both have 11 or more
//! high-card points and `--min-combined` together, the opponents' cards are
//! dealt again `--redeals` times and each deal is solved double dummy from
//! before the opening lead, in notrump and in each suit that the side holds
//! eight or more of, with each of the side's hands as declarer.
//!
//! Each side is a line of JSON, written as it is done: its deal's seed, its
//! declarers, the strains (as `STRAINS` numbers them) and, for each redeal,
//! the tricks of each declarer in each strain.  The sides already in `--out`
//! are kept and not solved again, so a run can be stopped and started.

use bridge_deck::Cards;
use rand::SeedableRng;
use robot::datagen::{before_the_lead, SEATS, STRAINS};
use robot::Seat;
use std::collections::HashSet;
use std::io::Write;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

/// The most positions that a solver keeps (about 200 MB), so that the
/// hardest deals do not run out of memory: a hash table of 2²² slots, kept
/// below the seven eighths at which it would grow.
const TABLE_LIMIT: usize = 3_500_000;

/// A side of a deal to solve.
struct Side {
    seed: u64,
    hands: [Cards; 4],
    /// The side's two seats.
    declarers: [Seat; 2],
    strains: Vec<usize>,
    /// The tricks of the deal as it was, to start each search near.
    guesses: Vec<[usize; 2]>,
}

fn splitmix(mut x: u64) -> u64 {
    x = x.wrapping_add(0x9e3779b97f4a7c15);
    x = (x ^ (x >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
    x = (x ^ (x >> 27)).wrapping_mul(0x94d049bb133111eb);
    x ^ (x >> 31)
}

fn main() {
    let mut args = std::env::args().skip(1);
    let (mut data, mut out) = (None, None);
    let (mut sides, mut redeals, mut threads, mut min_combined, mut seed) = (2000usize, 20usize, 8usize, 25u8, 1u64);
    while let Some(flag) = args.next() {
        let mut value = || args.next().unwrap_or_else(|| panic!("{flag} needs a value"));
        match flag.as_str() {
            "--data" => data = Some(value()),
            "--out" => out = Some(value()),
            "--sides" => sides = value().parse().unwrap(),
            "--redeals" => redeals = value().parse().unwrap(),
            "--threads" => threads = value().parse().unwrap(),
            "--min-combined" => min_combined = value().parse().unwrap(),
            "--seed" => seed = value().parse().unwrap(),
            _ => panic!("unknown flag {flag}"),
        }
    }
    let (data, out) = (data.expect("--data"), out.expect("--out"));
    let text = std::fs::read_to_string(&data).expect("cannot read --data");
    let mut candidates: Vec<(u64, Side)> = Vec::new();
    for line in text.lines().filter(|line| !line.trim().is_empty()) {
        let record: serde_json::Value = serde_json::from_str(line).expect("a deal's JSON on each line");
        let deal = record["seed"].as_u64().expect("a seed");
        let hands: [Cards; 4] = SEATS.map(|seat| record["hands"][seat.name()].as_str().expect("a hand").parse().expect("a hand"));
        let hand = |seat: Seat| hands[SEATS.iter().position(|&s| s == seat).unwrap()];
        for (n, first) in [Seat::South, Seat::West].into_iter().enumerate() {
            let declarers = [first, first + 2];
            let [a, b] = declarers.map(|seat| hand(seat).values());
            if a.hcp < 11 || b.hcp < 11 || a.hcp + b.hcp < min_combined {
                continue;
            }
            let strains: Vec<usize> = STRAINS
                .iter()
                .enumerate()
                .filter(|(_, strain)| strain.is_none_or(|suit| a.length[suit] + b.length[suit] >= 8))
                .map(|(s, _)| s)
                .collect();
            let guess = |seat: Seat, s: usize| record["tricks"][seat.name()][s].as_u64().map_or(9, |t| t as usize);
            let guesses = strains.iter().map(|&s| declarers.map(|seat| guess(seat, s))).collect();
            let key = splitmix(splitmix(deal * 2 + n as u64) ^ seed);
            candidates.push((key, Side { seed: deal, hands, declarers, strains, guesses }));
        }
    }
    let total = candidates.len();
    candidates.sort_by_key(|(key, _)| *key);
    candidates.truncate(sides);
    let done: HashSet<(u64, String)> = std::fs::read_to_string(&out)
        .unwrap_or_default()
        .lines()
        .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
        .map(|v| (v["seed"].as_u64().unwrap(), v["declarers"][0].as_str().unwrap().to_string()))
        .collect();
    let todo: Vec<Side> =
        candidates.into_iter().map(|(_, side)| side).filter(|side| !done.contains(&(side.seed, side.declarers[0].name().to_string()))).collect();
    eprintln!("{total} sides fit; {} chosen are left to solve, {} done", todo.len(), done.len());
    let file = Mutex::new(std::fs::OpenOptions::new().create(true).append(true).open(&out).expect("cannot open --out"));
    let (next, written) = (AtomicUsize::new(0), AtomicUsize::new(0));
    let started = std::time::Instant::now();
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                while let Some(side) = todo.get(next.fetch_add(1, Ordering::Relaxed)) {
                    let line = solve(side, redeals);
                    let mut file = file.lock().unwrap();
                    writeln!(file, "{line}").unwrap();
                    file.flush().unwrap();
                    let n = written.fetch_add(1, Ordering::Relaxed) + 1;
                    if n.is_multiple_of(20) {
                        eprintln!("{n} of {} sides in {:.0?}", todo.len(), started.elapsed());
                    }
                }
            });
        }
    });
    eprintln!("{} sides in {:.1?}", written.load(Ordering::Relaxed), started.elapsed());
}

/// The tricks of each redeal of `side`, as a line of JSON.
fn solve(side: &Side, redeals: usize) -> serde_json::Value {
    let index = |seat: Seat| SEATS.iter().position(|&s| s == seat).unwrap();
    let ours = side.hands[index(side.declarers[0])] + side.hands[index(side.declarers[1])];
    let mut rng = rand::rngs::StdRng::seed_from_u64(splitmix(side.seed * 2 + index(side.declarers[0]) as u64));
    let deals: Vec<[Cards; 4]> = (0..redeals)
        .map(|_| {
            let mut rest = Cards::ALL - ours;
            let left = rest.pick_rng(&mut rng, 13).unwrap();
            let mut hands = side.hands;
            hands[index(side.declarers[0] + 1)] = left;
            hands[index(side.declarers[0] + 3)] = rest;
            hands
        })
        .collect();
    let mut tricks = vec![vec![[0usize; 2]; side.strains.len()]; redeals];
    // A solver for each deal and strain, as `resolve_record` has: one kept
    // across deals keeps every deal's positions, and runs out of memory.
    for (k, &s) in side.strains.iter().enumerate() {
        for (r, hands) in deals.iter().enumerate() {
            let mut solver = bridge_solver::DoubleDummy::new(STRAINS[s]).with_table_limit(TABLE_LIMIT);
            let seated = robot::Seated::new(SEATS.map(|seat| hands[index(seat)]));
            for d in 0..2 {
                tricks[r][k][d] = before_the_lead(seated, side.declarers[d], side.guesses[k][d], &mut solver);
            }
        }
    }
    serde_json::json!({
        "seed": side.seed,
        "declarers": side.declarers.map(|seat| seat.name()),
        "strains": side.strains,
        "tricks": tricks,
    })
}
