//! Sets up, checks and scores a tournament of AI players at `text-game`
//! tables, so that models can be compared on the same boards.
//!
//! ```text
//! tournament setup  RUN --label LABEL [--boards N] [--offset N] [--sides ns,ew]
//!                       [--system SYSTEM] [--advice full|short|none] [--binary PATH]
//!                       [--boards-file FILE] [--force]
//! tournament status RUN
//! tournament score  RUN
//! ```
//!
//! A tournament has each player pair (two players of one model and setting)
//! play against the robots, and not against each other, since a player costs
//! tokens.  On each board the pair plays both sides, North-South in one table
//! and East-West in another, and each result is scored in IMPs against what
//! the robots score for that side on the board when they play alone.
//!
//! **`setup`** takes the first `--boards` seeds of `tournament/boards-v1.txt`
//! (after `--offset`), and for each makes a table in `RUN/tables` for each of
//! the `--sides` (both by default), with robots in the other seats, and a
//! table in `RUN/baseline` that the robots play alone.  It writes the prompt
//! of each player to `RUN/prompts`, from `tournament/prompt.md` (the seat's
//! name and the table's path are in it, the seed is not), and
//! `RUN/manifest.json`.  Starting each player on its prompt, in a model and
//! at an effort of the experimenter's choice, is up to the harness that has
//! the players, and `tournament` does not start them.
//!
//! **`status`** says how many of the tables are finished.
//!
//! **`score`** reads the finished tables with `text-game result` and writes
//! `RUN/results.jsonl` and a summary.  The robots with the play model are
//! deterministic, so one baseline serves every tournament on the board set.
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

const BOARDS: &str = include_str!("../../../tournament/boards-v1.txt");
const PROMPT: &str = include_str!("../../../tournament/prompt.md");

/// What `setup` made, as `manifest.json`.
#[derive(Serialize, Deserialize)]
struct Manifest {
    label: String,
    system: String,
    advice: String,
    /// The sides that the pair plays, `ns` and `ew`.
    sides: Vec<String>,
    binary: String,
    commit: Option<String>,
    /// The seed of each board, from the first.
    boards: Vec<u64>,
}

fn die(message: impl std::fmt::Display) -> ! {
    eprintln!("tournament: {message}");
    std::process::exit(1)
}

/// The seats of a side, `ns` or `ew`.
fn side_seats(side: &str) -> [&'static str; 2] {
    match side {
        "ns" => ["south", "north"],
        "ew" => ["west", "east"],
        other => die(format!("no side {other}: ns or ew")),
    }
}

/// The seat opposite `seat`.
fn partner(seat: &str) -> &'static str {
    match seat {
        "north" => "south",
        "south" => "north",
        "east" => "west",
        _ => "east",
    }
}

fn capitalised(text: &str) -> String {
    let mut chars = text.chars();
    chars.next().map(|c| c.to_uppercase().chain(chars).collect()).unwrap_or_default()
}

/// Runs `binary` with `args`, returning whether it succeeded and what it
/// printed.
fn run(binary: &str, args: &[&str]) -> (bool, String) {
    let output = Command::new(binary).args(args).output().unwrap_or_else(|e| die(format!("{binary}: {e}")));
    (output.status.success(), String::from_utf8_lossy(&output.stdout).into_owned())
}

#[derive(Default)]
struct Options {
    words: Vec<String>,
    boards: Option<usize>,
    offset: Option<usize>,
    sides: Option<String>,
    system: Option<String>,
    advice: Option<String>,
    label: Option<String>,
    binary: Option<String>,
    boards_file: Option<String>,
    force: bool,
}

impl Options {
    fn parse(args: impl Iterator<Item = String>) -> Options {
        let mut args = args;
        let mut options = Options::default();
        while let Some(arg) = args.next() {
            let mut value = || args.next().unwrap_or_else(|| die(format!("{arg} needs a value")));
            let number = |text: String| text.parse().unwrap_or_else(|_| die(format!("{arg} is a whole number, not {text}")));
            match arg.as_str() {
                "--boards" => options.boards = Some(number(value())),
                "--offset" => options.offset = Some(number(value())),
                "--sides" => options.sides = Some(value()),
                "--system" => options.system = Some(value()),
                "--advice" => options.advice = Some(value()),
                "--label" => options.label = Some(value()),
                "--binary" => options.binary = Some(value()),
                "--boards-file" => options.boards_file = Some(value()),
                "--force" => options.force = true,
                flag if flag.starts_with("--") => die(format!("unknown flag {flag}")),
                _ => options.words.push(arg),
            }
        }
        options
    }

    /// The directory of the run, the first word after the command.
    fn run_dir(&self) -> PathBuf {
        PathBuf::from(self.words.first().unwrap_or_else(|| die("which run directory?")))
    }
}

/// The name of board number `index`, from 1.
fn board_name(index: usize) -> String {
    format!("b{index:03}")
}

fn read_manifest(dir: &Path) -> Manifest {
    let file = dir.join("manifest.json");
    let text = std::fs::read_to_string(&file).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
    serde_json::from_str(&text).unwrap_or_else(|e| die(format!("{}: {e}", file.display())))
}

fn setup(options: &Options) {
    let dir = options.run_dir();
    if dir.join("manifest.json").exists() && !options.force {
        die(format!("{} has a tournament already (--force replaces it)", dir.display()));
    }
    let sides: Vec<String> = options.sides.as_deref().unwrap_or("ns,ew").split(',').map(str::to_lowercase).collect();
    for side in &sides {
        side_seats(side);
    }
    let label = options.label.clone().unwrap_or_else(|| die("--label says who the players are, such as haiku-high"));
    let advice = options.advice.clone().unwrap_or_else(|| "full".to_string());
    let system = options.system.clone().unwrap_or_else(|| "sayc".to_string());
    let binary = options.binary.clone().map(PathBuf::from).unwrap_or_else(|| {
        std::env::current_exe().unwrap().with_file_name("text-game")
    });
    let binary = binary.canonicalize().unwrap_or_else(|e| die(format!("{}: {e}", binary.display()))).display().to_string();
    let text = options.boards_file.as_ref().map_or_else(
        || BOARDS.to_string(),
        |file| std::fs::read_to_string(file).unwrap_or_else(|e| die(format!("{file}: {e}"))),
    );
    let seeds: Vec<u64> = text
        .lines()
        .filter(|line| !line.trim().is_empty() && !line.starts_with('#'))
        .map(|line| line.trim().parse().unwrap_or_else(|_| die(format!("not a seed: {line}"))))
        .skip(options.offset.unwrap_or(0))
        .take(options.boards.unwrap_or(8))
        .collect();
    if seeds.is_empty() {
        die("no boards");
    }
    for sub in ["tables", "baseline", "prompts"] {
        std::fs::create_dir_all(dir.join(sub)).unwrap_or_else(|e| die(e));
    }
    for (i, &seed) in seeds.iter().enumerate() {
        let name = board_name(i + 1);
        let seed_text = seed.to_string();
        let baseline = dir.join("baseline").join(format!("{name}.json")).display().to_string();
        let (ok, out) = run(&binary, &["new", &baseline, "--seed", &seed_text, "--system", &system, "--humans", "none", "--force"]);
        if !ok {
            die(format!("text-game new failed: {out}"));
        }
        for side in &sides {
            let seats = side_seats(side);
            let table = dir.join("tables").join(format!("{name}-{side}.json")).display().to_string();
            let players: Vec<String> = seats.iter().map(|seat| format!("{seat}={label}")).collect();
            let mut args = vec!["new", &table, "--seed", &seed_text, "--system", &system, "--humans", side, "--advice", &advice];
            for player in &players {
                args.extend(["--player", player]);
            }
            args.push("--force");
            let (ok, out) = run(&binary, &args);
            if !ok {
                die(format!("text-game new failed: {out}"));
            }
            for seat in seats {
                let file = dir.join("prompts").join(format!("{name}-{side}-{seat}.txt"));
                std::fs::write(&file, prompt(seat, &binary, &table, &advice)).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
            }
        }
    }
    let commit = Command::new("git").args(["rev-parse", "--short", "HEAD"]).output().ok().filter(|o| o.status.success()).map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());
    let manifest = Manifest { label, system, advice, sides, binary, commit, boards: seeds };
    std::fs::write(dir.join("manifest.json"), serde_json::to_string_pretty(&manifest).unwrap()).unwrap_or_else(|e| die(e));
    println!(
        "{} boards, {} tables and {} prompts in {}",
        manifest.boards.len(),
        manifest.boards.len() * manifest.sides.len(),
        manifest.boards.len() * manifest.sides.len() * 2,
        dir.display()
    );
}

/// The prompt for the player in `seat`, who has the seat opposite for a partner.
fn prompt(seat: &str, binary: &str, table: &str, advice: &str) -> String {
    let friend = partner(seat);
    let ours = seat == "north" || seat == "south";
    PROMPT
        .replace("{SEAT}", &seat.to_uppercase())
        .replace("{PARTNER}", &format!(", partner of {} (a second agent)", friend.to_uppercase()))
        .replace("{OPPONENTS}", if ours { "robots East and West" } else { "robots North and South" })
        .replace(
            "{ADVICE}",
            match advice {
                "full" => " then advice as HTML (the robot's suggestion; just a hint),",
                "short" => " then a line of advice (the robot's suggestion; just a hint),",
                _ => "",
            },
        )
        .replace("{DUMMY}", &format!("{}'s", capitalised(friend)))
        .replace("{BIN}", binary)
        .replace("{TABLE}", table)
        .replace("{seat}", seat)
}

/// Whether the hand at `table` is over.
fn finished(binary: &str, table: &Path) -> bool {
    let (ok, out) = run(binary, &["show", &table.display().to_string()]);
    ok && out.contains("Status: The hand is over.")
}

/// The names of the tables of the run, board by board and side by side.
fn tables(manifest: &Manifest) -> Vec<(usize, String, String)> {
    (1..=manifest.boards.len())
        .flat_map(|i| manifest.sides.iter().map(move |side| (i, side.clone(), format!("{}-{side}.json", board_name(i)))))
        .collect()
}

fn status(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let tables = tables(&manifest);
    let waiting: Vec<&str> = tables
        .iter()
        .filter(|(_, _, file)| !finished(&manifest.binary, &dir.join("tables").join(file)))
        .map(|(_, _, file)| file.trim_end_matches(".json"))
        .collect();
    println!(
        "{} of {} tables finished{}",
        tables.len() - waiting.len(),
        tables.len(),
        if waiting.is_empty() { String::new() } else { format!(", waiting: {}", waiting.join(" ")) }
    );
}

/// The difference of two scores in IMPs, with the sign of the difference.
fn imps(difference: i32) -> i32 {
    const FROM: [i32; 24] = [
        15, 45, 85, 125, 165, 215, 265, 315, 365, 425, 495, 595, 745, 895, 1095, 1295, 1495, 1745, 1995, 2245, 2495, 2995, 3495, 3995,
    ];
    FROM.iter().filter(|&&from| difference.abs() >= from).count() as i32 * difference.signum()
}

/// `text-game result` of a table, or `None` if it is not over.
fn result(binary: &str, table: &Path) -> Option<Value> {
    let (ok, out) = run(binary, &["result", &table.display().to_string()]);
    if ok { serde_json::from_str(&out).ok() } else { None }
}

/// A result as the side that the players are on sees it: the score and what
/// the bidding and the play cost.
struct Seen {
    score: i32,
    bidding: i32,
    play: i32,
    contract: String,
}

fn seen(result: &Value, north_south: bool) -> Seen {
    let sign = if north_south { 1 } else { -1 };
    let number = |key: &str| result[key].as_i64().unwrap_or(0) as i32 * sign;
    let contract = match result["contract"].as_object() {
        Some(c) => format!(
            "{} {} {}t {:+}",
            c["bid"].as_str().unwrap_or("?"),
            c["declarer"].as_str().unwrap_or("?"),
            c["tricks"],
            number("ns_score")
        ),
        None => "passed out".to_string(),
    };
    Seen { score: number("ns_score"), bidding: number("ns_bidding_cost"), play: number("ns_play_cost"), contract }
}

/// A finished table, scored against the robots' baseline on its board.
struct Scored {
    board: usize,
    side: String,
    table: Value,
    baseline: Value,
}

fn score(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let tables = tables(&manifest);
    let next = AtomicUsize::new(0);
    let found: Mutex<Vec<(usize, Scored)>> = Mutex::new(Vec::new());
    let workers = std::thread::available_parallelism().map_or(1, |n| n.get()).min(tables.len());
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| loop {
                let k = next.fetch_add(1, Ordering::SeqCst);
                let Some((board, side, file)) = tables.get(k) else { break };
                let baseline = dir.join("baseline").join(format!("{}.json", board_name(*board)));
                let table = result(&manifest.binary, &dir.join("tables").join(file));
                let baseline = table.as_ref().and_then(|_| result(&manifest.binary, &baseline));
                if let (Some(table), Some(baseline)) = (table, baseline) {
                    found.lock().unwrap().push((k, Scored { board: *board, side: side.clone(), table, baseline }));
                }
            });
        }
    });
    let mut found = found.into_inner().unwrap();
    found.sort_by_key(|(k, _)| *k);
    if found.is_empty() {
        die("no finished tables");
    }
    let mut lines = String::new();
    let mut all: Vec<f64> = Vec::new();
    let mut by_side = [(0, 0), (0, 0)];
    let (mut players, mut robots) = ([0; 2], [0; 2]);
    println!("{}: {} of {} tables finished ({}, advice {})", manifest.label, found.len(), tables.len(), manifest.system, manifest.advice);
    println!("{:<6} {:<4} {:<26} {:<26} {:>5}", "board", "side", "players", "robots", "IMPs");
    for (_, scored) in &found {
        let north_south = scored.side == "ns";
        let (a, b) = (seen(&scored.table, north_south), seen(&scored.baseline, north_south));
        let imps = imps(a.score - b.score);
        all.push(f64::from(imps));
        let slot = &mut by_side[usize::from(!north_south)];
        slot.0 += imps;
        slot.1 += 1;
        players[0] += a.bidding;
        players[1] += a.play;
        robots[0] += b.bidding;
        robots[1] += b.play;
        println!("{:<6} {:<4} {:<26} {:<26} {:>5}", board_name(scored.board), scored.side, a.contract, b.contract, imps);
        lines += &json!({
            "board": board_name(scored.board), "seed": manifest.boards[scored.board - 1], "label": manifest.label,
            "side": scored.side, "imps": imps, "players": scored.table, "robots": scored.baseline,
        })
        .to_string();
        lines.push('\n');
    }
    std::fs::write(dir.join("results.jsonl"), lines).unwrap_or_else(|e| die(e));
    let n = all.len() as f64;
    let total: f64 = all.iter().sum();
    let mean = total / n;
    let error = if all.len() > 1 { (all.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / (n - 1.0)).sqrt() / n.sqrt() } else { f64::NAN };
    println!("Total {total:+} IMPs for the players over {} tables: {mean:+.2} a table (standard error {error:.2}).", all.len());
    for (name, (imps, tables)) in ["North-South", "East-West"].iter().zip(by_side) {
        if tables > 0 {
            println!("  {name}: {imps:+} IMPs over {tables} tables");
        }
    }
    println!("Cost a table, in points against best play by everyone (lower is better):");
    println!("  bidding: players {:.0}, robots {:.0}", f64::from(players[0]) / n, f64::from(robots[0]) / n);
    println!("  play:    players {:.0}, robots {:.0}", f64::from(players[1]) / n, f64::from(robots[1]) / n);
    println!("Written to {}", dir.join("results.jsonl").display());
}

fn main() {
    let mut args = std::env::args().skip(1);
    let command = args.next().unwrap_or_else(|| die("setup, status or score"));
    let options = Options::parse(args);
    match command.as_str() {
        "setup" => setup(&options),
        "status" => status(&options),
        "score" => score(&options),
        other => die(format!("no command {other}: setup, status or score")),
    }
}
