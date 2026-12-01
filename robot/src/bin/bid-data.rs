//! Deals hands, bids each several ways and plays every contract out, to give
//! a model data for learning to bid naturally.
//!
//! ```text
//! bid-data --out FILE --model FILE [--deals 1000] [--first 0] [--auctions 8]
//!          [--system sheets|sayc|2/1] [--spread 3] [--seconds LIMIT]
//!          [--threads 4]
//! ```
//!
//! Each deal is one line of JSON in FILE: the seed (which gives the deal and
//! the dealer back), the hands, and for each of up to `--auctions` auctions
//! the contract it ends in, the tricks its declarer takes when the best play
//! model plays it out, and which call is the final contract bid.  The first
//! auction is always the table's own, and the others differ from it only in
//! the final contract bid, which is changed to another natural bid that
//! is true of the hand (or to a pass).  See `robot::datagen`.

use robot::datagen::{deal_record, Fudge, Player};
use robot::BiddingSystem;
use std::io::Write;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Mutex;

fn main() {
    let mut args = std::env::args().skip(1);
    let (mut out, mut deals, mut first, mut auctions, mut threads) = (None, 1000u64, 0u64, 8, 4);
    let mut system = BiddingSystem::Sheets;
    let mut seconds: Option<f64> = None;
    let mut model: Option<String> = None;
    let mut fudge = Fudge { spread: 3 };
    while let Some(flag) = args.next() {
        let mut value = || args.next().unwrap_or_else(|| panic!("{flag} needs a value"));
        match flag.as_str() {
            "--out" => out = Some(value()),
            "--deals" => deals = value().parse().expect("--deals"),
            "--first" => first = value().parse().expect("--first"),
            "--auctions" => auctions = value().parse().expect("--auctions"),
            "--threads" => threads = value().parse().expect("--threads"),
            "--seconds" => seconds = Some(value().parse::<f64>().expect("--seconds")),
            "--spread" => fudge.spread = value().parse().expect("--spread"),
            "--model" => model = Some(value()),
            "--system" => {
                system = match value().as_str() {
                    "sheets" => BiddingSystem::Sheets,
                    "sayc" => BiddingSystem::Sayc,
                    "2/1" => BiddingSystem::TwoOverOne,
                    other => panic!("unknown system {other}"),
                }
            }
            other => panic!("unknown argument {other}"),
        }
    }
    let model = model.expect("--model FILE: a play model, in a file named for its shape, as contest-player reads");
    let seed_base = first;
    let out = out.expect("usage: bid-data --out FILE --model FILE [--deals N] [--first SEED] [--auctions K] [--system S] [--spread N] [--seconds T] [--threads N]");
    let file = Mutex::new(std::io::BufWriter::new(
        std::fs::File::create(&out).expect("cannot create --out"),
    ));
    let next = AtomicU64::new(first);
    let written = AtomicU64::new(0);
    let started = std::time::Instant::now();
    std::thread::scope(|scope| {
        for thread in 0..threads {
            let (model, file, next, written) = (&model, &file, &next, &written);
            scope.spawn(move || {
                let mut player = Player::new(system, model, seed_base ^ thread as u64);
                loop {
                    let seed = next.fetch_add(1, Ordering::Relaxed);
                    if seed >= first + deals
                        || seconds.is_some_and(|limit| started.elapsed().as_secs_f64() > limit)
                    {
                        break;
                    }
                    let record = deal_record(seed, system, auctions, fudge, &mut player);
                    let mut file = file.lock().unwrap();
                    writeln!(file, "{record}").unwrap();
                    file.flush().unwrap();
                    written.fetch_add(1, Ordering::Relaxed);
                    if written.load(Ordering::Relaxed).is_multiple_of(100) {
                        eprintln!("{} deals in {:.0?}", written.load(Ordering::Relaxed), started.elapsed());
                    }
                }
            });
        }
    });
    file.lock().unwrap().flush().unwrap();
    eprintln!("{} deals in {:.1?}", written.load(Ordering::Relaxed), started.elapsed());
}
