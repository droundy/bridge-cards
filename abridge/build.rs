//! Writes the bidding booklets, a page of HTML for each system, for the
//! server to include as they are.  They are written from the bidding tables,
//! which the server itself does not link (it depends on bridge-game alone),
//! so that it does none of that work.  Unoptimised, as build scripts are
//! compiled, they take up to 16 seconds each, so they are written at once.
use bridge_player::BiddingSystem;
use std::path::PathBuf;

fn main() {
    let out = PathBuf::from(std::env::var("OUT_DIR").expect("cargo sets OUT_DIR"));
    let written: Vec<(&str, String)> = std::thread::scope(|scope| {
        let writing = BiddingSystem::ALL.map(|system| {
            scope.spawn(move || {
                let html = bridge_player::booklet(system.slug()).expect("every system has a booklet");
                (system.slug(), html)
            })
        });
        writing.into_iter().map(|thread| thread.join().expect("a booklet could not be written")).collect()
    });
    // The booklets by slug, in the order of `BiddingSystem::ALL`, for the
    // server to `include!`.
    let mut list = String::from("[\n");
    for (slug, html) in written {
        let file = out.join(format!("booklet-{slug}.html"));
        std::fs::write(&file, html).expect("the booklet could not be saved");
        list += &format!("    ({slug:?}, include_str!({:?})),\n", file.display().to_string());
    }
    list += "]\n";
    std::fs::write(out.join("booklets.rs"), list).expect("the list of booklets could not be saved");
    // Cargo runs this again whenever bridge-player changes, since the script
    // is built again then; nothing else that it reads is in this package.
    println!("cargo::rerun-if-changed=build.rs");
}
