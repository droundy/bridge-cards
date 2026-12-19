//! A team match between this version of the bidding and another, built
//! from its own code: the other version runs as a separate test binary
//! ([`bid_server`]), and [`team_match`] asks it for the calls of its seats.

use super::*;
use std::io::{BufRead, Write};

/// The call of `record`'s next bidder after `bids`, by its system's table.
fn next_call(tables: &[(BiddingSystem, std::sync::Arc<Convention>)], record: &Record, bids: &[Bid]) -> Bid {
    if bids.len() >= 60 {
        return Bid::Pass;
    }
    let table = &tables.iter().find(|(s, _)| *s == record.system).unwrap().1;
    table.bid_for(bids, &record.hands[record.dealer + bids.len()].into())
}

fn tables() -> Vec<(BiddingSystem, std::sync::Arc<Convention>)> {
    BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect()
}

/// Answers requests for calls on its standard input, for [`team_match`]: each
/// line names a deal of the data by its seed and the calls so far, and a
/// line `END` ends a batch, whose calls are written in order, each as `CALL`
/// and the call, and then `END`.
#[test]
#[ignore = "serves calls to another version's team_match"]
fn bid_server() {
    let tables = tables();
    let by_seed: HashMap<u64, Record> = records().into_iter().map(|r| (r.seed, r)).collect();
    let mut batch: Vec<(u64, Vec<Bid>)> = Vec::new();
    let stdout = std::io::stdout();
    for line in std::io::stdin().lock().lines() {
        let line = line.unwrap();
        if line == "END" {
            let calls: Vec<Bid> = batch.par_iter().map(|(seed, bids)| next_call(&tables, &by_seed[seed], bids)).collect();
            let mut out = stdout.lock();
            for call in calls {
                writeln!(out, "CALL {}", crate::ai::bids_string(&[call])).unwrap();
            }
            writeln!(out, "END").unwrap();
            out.flush().unwrap();
            batch.clear();
        } else {
            let mut words = line.split_whitespace();
            let seed = words.next().unwrap().parse().unwrap();
            batch.push((seed, words.map(|w| parse_call(w).unwrap()).collect()));
        }
    }
}

/// A team match on the test deals of the data, at most `COMPETE_DEALS` of
/// them, between this version and the one whose test binary is
/// `MATCH_OPPONENT` (which must have [`bid_server`]): at one table this version
/// sits North–South, at the other East–West, every call is made by the
/// version whose seat it is, by each deal's system, and each table's final
/// contract is scored in double dummy as the data give it, doubled if the
/// auction doubled it.  Prints this version's IMPs a deal, and writes each
/// deal's to `SCORE_OUT` with the auctions.
#[test]
#[ignore = "needs another version's test binary"]
fn team_match() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let opponent = std::env::var("MATCH_OPPONENT").expect("MATCH_OPPONENT names the other version's test binary");
    let mut server = std::process::Command::new(opponent)
        .args(["--ignored", "--exact", "ai::compete::tests::team_match::bid_server", "--nocapture"])
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut to_server = server.stdin.take().unwrap();
    let mut from_server = std::io::BufReader::new(server.stdout.take().unwrap()).lines();
    let tables = tables();
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let started = std::time::Instant::now();
    // Each deal at two tables: at the first this version sits North–South.
    let mut auctions: Vec<Vec<Bid>> = vec![Vec::new(); 2 * records.len()];
    let ours = |table: usize, seat: Seat| (seat == Seat::North || seat == Seat::South) == table.is_multiple_of(2);
    let done = |bids: &[Bid]| bids.len() >= 4 && bids[bids.len() - 3..] == [Bid::Pass, Bid::Pass, Bid::Pass];
    loop {
        let open: Vec<usize> = (0..auctions.len()).filter(|&t| !done(&auctions[t])).collect();
        if open.is_empty() {
            break;
        }
        let (mine, theirs): (Vec<usize>, Vec<usize>) = open.into_iter().partition(|&t| ours(t, records[t / 2].dealer + auctions[t].len()));
        for &t in &theirs {
            writeln!(to_server, "{} {}", records[t / 2].seed, crate::ai::bids_string(&auctions[t])).unwrap();
        }
        writeln!(to_server, "END").unwrap();
        to_server.flush().unwrap();
        let calls: Vec<Bid> = mine.par_iter().map(|&t| next_call(&tables, &records[t / 2], &auctions[t])).collect();
        for (&t, call) in mine.iter().zip(calls) {
            auctions[t].push(call);
        }
        let mut answered = 0;
        for line in from_server.by_ref() {
            let line = line.unwrap();
            if line == "END" {
                break;
            }
            if let Some(call) = line.strip_prefix("CALL ") {
                auctions[theirs[answered]].push(parse_call(call).unwrap());
                answered += 1;
            }
        }
        assert_eq!(answered, theirs.len(), "the other version answered too few calls");
    }
    drop(to_server);
    server.wait().unwrap();
    let gains: Vec<i32> = records
        .iter()
        .enumerate()
        .map(|(i, record)| {
            let ns = |t: usize| our_score(record, &auctions[t], record.dealer, Seat::South, false);
            imps(ns(2 * i) - ns(2 * i + 1))
        })
        .collect();
    if let Ok(path) = std::env::var("SCORE_OUT") {
        let lines: Vec<String> = records
            .iter()
            .enumerate()
            .map(|(i, r)| format!("{} {:?} {} | {} | {}", r.seed, r.system, gains[i], crate::ai::bids_string(&auctions[2 * i]), crate::ai::bids_string(&auctions[2 * i + 1])))
            .collect();
        std::fs::write(path, lines.join("\n") + "\n").unwrap();
    }
    let report = |name: &str, gains: &[i32]| {
        let n = gains.len().max(2) as f64;
        let mean = gains.iter().map(|&g| f64::from(g)).sum::<f64>() / n;
        let variance = gains.iter().map(|&g| (f64::from(g) - mean).powi(2)).sum::<f64>() / (n - 1.0);
        println!(
            "{name}: {} deals in {:.0} s, {} with different results; this version gains {:+} IMPs, {:+.4} a deal (standard error {:.4})",
            gains.len(),
            started.elapsed().as_secs_f64(),
            gains.iter().filter(|&&g| g != 0).count(),
            gains.iter().sum::<i32>(),
            mean,
            (variance / n).sqrt()
        );
    };
    report("All systems", &gains);
    for system in BiddingSystem::ALL {
        let of: Vec<i32> = records.iter().zip(&gains).filter(|(r, _)| r.system == system).map(|(_, &g)| g).collect();
        report(&format!("{system:?}"), &of);
    }
}
