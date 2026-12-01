//! Turns the deals that `bid-data` wrote into rows for a model that predicts
//! the declarer's tricks from the declarer's hand and what dummy's calls show.
//!
//! ```text
//! bid-features --out FILE [--system sheets|sayc|2/1] [--every N] DATA.jsonl ...
//! ```
//!
//! Each auction that was played gives a row of `TricksRow::BYTES` bytes (see
//! `robot::datagen::TricksRow`).  With `--every N`, only the deals whose seed is
//! a multiple of N are used.  The files are read at once, one thread each.

use robot::datagen::tricks_rows;
use robot::BiddingSystem;
use std::io::{BufRead, Write};

fn main() {
    let mut args = std::env::args().skip(1);
    let (mut out, mut every, mut files) = (None, 1u64, Vec::new());
    let mut system = BiddingSystem::Sheets;
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--out" => out = args.next(),
            "--every" => every = args.next().expect("--every N").parse().expect("--every"),
            "--system" => {
                system = match args.next().expect("--system S").as_str() {
                    "sheets" => BiddingSystem::Sheets,
                    "sayc" => BiddingSystem::Sayc,
                    "2/1" => BiddingSystem::TwoOverOne,
                    other => panic!("unknown system {other}"),
                }
            }
            _ => files.push(arg),
        }
    }
    let out = out.expect("usage: bid-features --out FILE [--system S] [--every N] DATA.jsonl ...");
    let table = system.convention();
    let results: Vec<Vec<u8>> = std::thread::scope(|scope| {
        let handles: Vec<_> = files
            .iter()
            .map(|file| {
                let table = &table;
                scope.spawn(move || {
                    let mut bytes = Vec::new();
                    let reader = std::io::BufReader::new(std::fs::File::open(file).expect("cannot read data"));
                    for line in reader.lines() {
                        let Ok(record) = serde_json::from_str::<serde_json::Value>(&line.unwrap()) else {
                            continue; // the last line of a run that was stopped
                        };
                        if record["seed"].as_u64().unwrap_or(0) % every != 0 {
                            continue;
                        }
                        for row in tricks_rows(table, &record) {
                            bytes.extend_from_slice(&row.to_bytes());
                        }
                    }
                    eprintln!("{file}: {} rows", bytes.len() / robot::datagen::TricksRow::BYTES);
                    bytes
                })
            })
            .collect();
        handles.into_iter().map(|h| h.join().unwrap()).collect()
    });
    let mut file = std::io::BufWriter::new(std::fs::File::create(out).expect("cannot create --out"));
    for bytes in results {
        file.write_all(&bytes).unwrap();
    }
}
