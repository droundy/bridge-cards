//! Sets up, checks and scores a tournament of AI players at `text-game`
//! tables, so that models can be compared on the same boards.
//!
//! ```text
//! tournament setup  RUN [--boards N] [--offset N] [--seats SEATS] [--system SYSTEM]
//!                       [--advice full|short|none] [--label LABEL] [--binary PATH]
//!                       [--boards-file FILE] [--force]
//! tournament status RUN
//! tournament score  RUN
//! ```
//!
//! **`setup`** takes the first `--boards` seeds of `tournament/boards-v1.txt`
//! (after `--offset`), and for each makes a table in `RUN/tables` for the
//! players at `--seats` (`south` by default; `south,north` for a pair, and
//! `east` or `east,west` for East-West) with robots in the other seats, and
//! a table in `RUN/baseline` that the robots play alone.  It writes the
//! prompt for each player to `RUN/prompts`, from `tournament/prompt.md`
//! (the seat's name and the table's path are in it, the seed is not), and
//! `RUN/manifest.json`.  Starting each player on its prompt, in a model and
//! at an effort of the experimenter's choice, is up to the harness that has
//! the players, and `tournament` does not start them.
//!
//! **`status`** says how many of the tables are finished.
//!
//! **`score`** reads the finished tables with `text-game result`, scores each
//! against the robots' baseline on the same board in IMPs, and writes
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
    seats: Vec<String>,
    binary: String,
    commit: Option<String>,
    /// The seed of each board, from the first.
    boards: Vec<u64>,
}

fn die(message: impl std::fmt::Display) -> ! {
    eprintln!("tournament: {message}");
    std::process::exit(1)
}

/// The seat that `text` names, as its full lower case name.
fn seat_name(text: &str) -> &'static str {
    match text.to_lowercase().as_str() {
        "n" | "north" => "north",
        "e" | "east" => "east",
        "s" | "south" => "south",
        "w" | "west" => "west",
        _ => die(format!("no seat {text}")),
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
    seats: Option<String>,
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
                "--seats" => options.seats = Some(value()),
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
    let seats: Vec<&str> = options.seats.as_deref().unwrap_or("south").split(',').map(seat_name).collect();
    let north_south = seats.iter().all(|&s| s == "north" || s == "south");
    if !north_south && !seats.iter().all(|&s| s == "east" || s == "west") {
        die("the players must all be North-South or all East-West");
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
    let humans = seats.join(",");
    let players: Vec<String> = seats.iter().map(|seat| format!("{seat}={label}")).collect();
    for (i, &seed) in seeds.iter().enumerate() {
        let name = board_name(i + 1);
        let table = dir.join("tables").join(format!("{name}.json")).display().to_string();
        let baseline = dir.join("baseline").join(format!("{name}.json")).display().to_string();
        let seed_text = seed.to_string();
        let mut args = vec!["new", &table, "--seed", &seed_text, "--system", &system, "--humans", &humans, "--advice", &advice];
        for player in &players {
            args.extend(["--player", player]);
        }
        args.push("--force");
        let (ok, out) = run(&binary, &args);
        if !ok {
            die(format!("text-game new failed: {out}"));
        }
        let (ok, out) = run(&binary, &["new", &baseline, "--seed", &seed_text, "--system", &system, "--humans", "none", "--force"]);
        if !ok {
            die(format!("text-game new failed: {out}"));
        }
        for &seat in &seats {
            let prompt = prompt(seat, &seats, &binary, &table, &advice);
            let file = dir.join("prompts").join(format!("{name}-{seat}.txt"));
            std::fs::write(&file, prompt).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
        }
    }
    let commit = Command::new("git").args(["rev-parse", "--short", "HEAD"]).output().ok().filter(|o| o.status.success()).map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());
    let manifest = Manifest { label, system, advice, seats: seats.iter().map(|s| s.to_string()).collect(), binary, commit, boards: seeds };
    std::fs::write(dir.join("manifest.json"), serde_json::to_string_pretty(&manifest).unwrap()).unwrap_or_else(|e| die(e));
    println!("{} boards in {}: prompts in {}/prompts, one for each player of each board", manifest.boards.len(), dir.display(), dir.display());
}

/// The prompt for the player in `seat`, of the players in `seats`.
fn prompt(seat: &str, seats: &[&str], binary: &str, table: &str, advice: &str) -> String {
    let friend = partner(seat);
    let pair = seats.contains(&friend);
    let ours = seat == "north" || seat == "south";
    PROMPT
        .replace("{SEAT}", &seat.to_uppercase())
        .replace(
            "{PARTNER}",
            &if pair {
                format!(", partner of {} (a second agent)", friend.to_uppercase())
            } else {
                format!(", whose partner {} is a robot", friend.to_uppercase())
            },
        )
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

fn status(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let done: Vec<bool> = (1..=manifest.boards.len())
        .map(|i| finished(&manifest.binary, &dir.join("tables").join(format!("{}.json", board_name(i)))))
        .collect();
    let waiting: Vec<String> = done.iter().enumerate().filter(|(_, &d)| !d).map(|(i, _)| board_name(i + 1)).collect();
    println!("{} of {} tables finished{}", done.iter().filter(|&&d| d).count(), done.len(), if waiting.is_empty() { String::new() } else { format!(", waiting: {}", waiting.join(" ")) });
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

fn score(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let north_south = manifest.seats.iter().all(|s| s == "north" || s == "south");
    let next = AtomicUsize::new(0);
    let found: Mutex<Vec<(usize, Value, Value)>> = Mutex::new(Vec::new());
    let workers = std::thread::available_parallelism().map_or(1, |n| n.get()).min(manifest.boards.len());
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| loop {
                let i = next.fetch_add(1, Ordering::SeqCst);
                if i >= manifest.boards.len() {
                    break;
                }
                let name = format!("{}.json", board_name(i + 1));
                let table = result(&manifest.binary, &dir.join("tables").join(&name));
                let baseline = result(&manifest.binary, &dir.join("baseline").join(&name));
                if let (Some(table), Some(baseline)) = (table, baseline) {
                    found.lock().unwrap().push((i, table, baseline));
                }
            });
        }
    });
    let mut found = found.into_inner().unwrap();
    found.sort_by_key(|(i, _, _)| *i);
    if found.is_empty() {
        die("no finished tables");
    }
    let mut lines = String::new();
    let (mut total, mut squares) = (0, 0.0);
    let (mut players, mut robots) = ([0; 2], [0; 2]);
    println!("{}: {} of {} boards finished ({}, advice {}, side {})", manifest.label, found.len(), manifest.boards.len(), manifest.system, manifest.advice, if north_south { "North-South" } else { "East-West" });
    println!("{:<6} {:<26} {:<26} {:>5}", "board", "players", "robots", "IMPs");
    for (i, table, baseline) in &found {
        let (a, b) = (seen(table, north_south), seen(baseline, north_south));
        let imps = imps(a.score - b.score);
        total += imps;
        squares += f64::from(imps) * f64::from(imps);
        players[0] += a.bidding;
        players[1] += a.play;
        robots[0] += b.bidding;
        robots[1] += b.play;
        println!("{:<6} {:<26} {:<26} {:>5}", board_name(i + 1), a.contract, b.contract, imps);
        lines += &json!({"board": board_name(i + 1), "seed": manifest.boards[*i], "label": manifest.label, "side": if north_south { "NS" } else { "EW" }, "imps": imps, "players": table, "robots": baseline}).to_string();
        lines.push('\n');
    }
    std::fs::write(dir.join("results.jsonl"), lines).unwrap_or_else(|e| die(e));
    let n = found.len() as f64;
    let mean = f64::from(total) / n;
    let error = if found.len() > 1 { ((squares - n * mean * mean) / (n - 1.0)).max(0.0).sqrt() / n.sqrt() } else { f64::NAN };
    println!("Total {total:+} IMPs for the players over {} boards: {mean:+.2} a board (standard error {error:.2}).", found.len());
    println!("Cost a board, in points against best play by everyone (lower is better):");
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
