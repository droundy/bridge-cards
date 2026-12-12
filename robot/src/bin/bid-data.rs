//! Deals hands, bids each by its system's table and plays every contract
//! out, the data that the points formula is fitted to and scored on.
//!
//! ```text
//! bid-data --out FILE --model FILE [--deals 1000] [--first 0]
//!          [--system mixed|sheets|sayc|two-over-one] [--seconds LIMIT]
//!          [--threads 4] [--double-dummy] [--slams]
//! ```
//!
//! Each deal is one line of JSON in FILE: the seed (which gives the deal and
//! the dealer back), the system, the hands, the auction that the system's
//! table bids, and the tricks that each declarer's side takes in each strain
//! when the play model plays it out (see `robot::datagen`).  With `mixed`
//! (the default) the systems take turns by the seed.  With `--double-dummy`
//! the play model chooses only the opening lead, and the tricks are those of
//! best play by everyone after it.  With `--slams` only the deals that slam
//! data choose (`robot::datagen::slam_record`, by the hands alone) are
//! written, with the tricks of the strong side's two declarers only, so that
//! `--deals` counts the seeds looked at, not the deals written.
use robot::datagen::{deal_record, slam_record, Player};
use robot::BiddingSystem;
use std::io::Write;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Mutex;

fn main() {
    let mut args = std::env::args().skip(1);
    let (mut out, mut deals, mut first, mut threads) = (None, 1000u64, 0u64, 4);
    let mut system: Option<BiddingSystem> = None;
    let mut seconds: Option<f64> = None;
    let mut model: Option<String> = None;
    let mut double_dummy = false;
    let mut slams = false;
    while let Some(flag) = args.next() {
        let mut value = || {
            args.next()
                .unwrap_or_else(|| panic!("{flag} needs a value"))
        };
        match flag.as_str() {
            "--out" => out = Some(value()),
            "--deals" => deals = value().parse().expect("--deals"),
            "--first" => first = value().parse().expect("--first"),
            "--threads" => threads = value().parse().expect("--threads"),
            "--seconds" => seconds = Some(value().parse::<f64>().expect("--seconds")),
            "--model" => model = Some(value()),
            "--double-dummy" => double_dummy = true,
            "--slams" => slams = true,
            "--system" => {
                system = match value().as_str() {
                    "mixed" => None,
                    "sheets" => Some(BiddingSystem::Sheets),
                    "sayc" => Some(BiddingSystem::Sayc),
                    "two-over-one" | "2/1" => Some(BiddingSystem::TwoOverOne),
                    other => panic!("unknown system {other}"),
                }
            }
            other => panic!("unknown argument {other}"),
        }
    }
    let model = model.expect(
        "--model FILE: a play model, in a file named for its shape, as contest-player reads",
    );
    let out = out.expect("usage: bid-data --out FILE --model FILE [--deals N] [--first SEED] [--system S] [--seconds T] [--threads N] [--double-dummy] [--slams]");
    let systems = [
        BiddingSystem::Sheets,
        BiddingSystem::Sayc,
        BiddingSystem::TwoOverOne,
    ];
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
                let mut player = Player::new(model, first ^ thread as u64);
                if double_dummy {
                    player = player.after_the_lead();
                }
                loop {
                    // Before a seed is taken, so that every one taken is looked at.
                    if seconds.is_some_and(|limit| started.elapsed().as_secs_f64() > limit) {
                        break;
                    }
                    let seed = next.fetch_add(1, Ordering::Relaxed);
                    if seed >= first + deals {
                        break;
                    }
                    let system = system.unwrap_or(systems[(seed % 3) as usize]);
                    let record = if slams {
                        match slam_record(seed, system, &mut player) {
                            Some(record) => record,
                            None => continue,
                        }
                    } else {
                        deal_record(seed, system, &mut player)
                    };
                    let mut file = file.lock().unwrap();
                    writeln!(file, "{record}").unwrap();
                    file.flush().unwrap();
                    let n = written.fetch_add(1, Ordering::Relaxed) + 1;
                    if n.is_multiple_of(1000) {
                        eprintln!("{n} deals in {:.0?}", started.elapsed());
                    }
                }
            });
        }
    });
    file.lock().unwrap().flush().unwrap();
    eprintln!(
        "{} deals of the {} seeds from {first} in {:.1?}",
        written.load(Ordering::Relaxed),
        next.load(Ordering::Relaxed).min(first + deals) - first,
        started.elapsed()
    );
}
