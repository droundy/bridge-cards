//! Sets up, checks and scores a tournament of AI players at `text-game`
//! tables, so that models can be compared on the same boards.
//!
//! ```text
//! tournament setup  RUN --label LABEL [--boards N] [--offset N] [--sides ns,ew]
//!                       [--system SYSTEM] [--advice full|short|none] [--binary PATH]
//!                       [--boards-file FILE] [--harness NAME] [--force]
//! tournament status RUN
//! tournament score  RUN
//! tournament event  RUN --board BNNN --side ns|ew --seat SEAT --kind start|timeout|command-error [--detail TEXT]
//! tournament compare RUN RUN... [--out FILE]
//! tournament list   [ROOT]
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
//! **`status`** says how many of the tables are finished, and for each that
//! is not, whose move it is, so that the player whose prompt is to be started
//! again (after a rate limit, say) is known: a table keeps every move, and a
//! player who starts again from its prompt carries on from them.
//!
//! **`score`** reads the finished tables with `text-game result` and writes
//! `RUN/results.jsonl` and `RUN/report.md`, which it also prints, always in
//! the same form.  The robots with the play model are deterministic, so one
//! baseline serves every tournament on the board set.
//!
//! **`compare`** puts scored runs on the same boards side by side, with the
//! difference of each pair of players on the tables that they all finished,
//! so that the difficulty of a board cancels, and prints it as markdown.
//!
//! **`list`** names the tournaments in a directory (by default
//! `~/bridge-tournaments`, where `setup` is meant to put them, so that every
//! tool that runs one finds the others' results) and their progress.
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
    /// What ran the players, such as `codex` or `claude-code`.
    #[serde(default)]
    harness: Option<String>,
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
    harness: Option<String>,
    out: Option<String>,
    board: Option<String>,
    side: Option<String>,
    seat: Option<String>,
    kind: Option<String>,
    detail: Option<String>,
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
                "--harness" => options.harness = Some(value()),
                "--out" => options.out = Some(value()),
                "--board" => options.board = Some(value()),
                "--side" => options.side = Some(value()),
                "--seat" => options.seat = Some(value()),
                "--kind" => options.kind = Some(value()),
                "--detail" => options.detail = Some(value()),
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
    try_read_manifest(dir).unwrap_or_else(|e| die(e))
}

/// The run's manifest, or why it cannot be read.
fn try_read_manifest(dir: &Path) -> Result<Manifest, String> {
    let file = dir.join("manifest.json");
    let text = std::fs::read_to_string(&file).map_err(|e| format!("{}: {e}", file.display()))?;
    serde_json::from_str(&text).map_err(|e| format!("{}: {e}", file.display()))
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
    let tournament = std::env::current_exe().unwrap_or_else(|e| die(e.to_string())).display().to_string();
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
                let table = TableInfo { side, board: &name, run: &dir, tournament: &tournament, binary: &binary, table: &table, advice: &advice };
                std::fs::write(&file, prompt(seat, &table)).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
            }
        }
    }
    let commit = Command::new("git").args(["rev-parse", "--short", "HEAD"]).output().ok().filter(|o| o.status.success()).map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());
    let manifest = Manifest { label, system, advice, sides, binary, commit, harness: options.harness.clone(), boards: seeds };
    std::fs::write(dir.join("manifest.json"), serde_json::to_string_pretty(&manifest).unwrap()).unwrap_or_else(|e| die(e));
    println!(
        "{} boards, {} tables and {} prompts in {}",
        manifest.boards.len(),
        manifest.boards.len() * manifest.sides.len(),
        manifest.boards.len() * manifest.sides.len() * 2,
        dir.display()
    );
}

/// What a prompt says about the table it is for.
struct TableInfo<'a> {
    side: &'a str,
    board: &'a str,
    run: &'a Path,
    tournament: &'a str,
    binary: &'a str,
    table: &'a str,
    advice: &'a str,
}

/// The prompt for the player in `seat`, who has the seat opposite for a partner.
fn prompt(seat: &str, info: &TableInfo) -> String {
    let TableInfo { side, board, run, tournament, binary, table, advice } = *info;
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
        .replace("{TOURNAMENT}", tournament)
        .replace("{TABLE}", table)
        .replace("{RUN}", &run.display().to_string())
        .replace("{BOARD}", board)
        .replace("{SIDE}", side)
        .replace("{seat}", seat)
}

/// How far the hand at `table` has got.
enum State {
    Over,
    /// The seat, in lower case, that has to move.
    ToMove(String),
    Unknown,
}

fn state(binary: &str, table: &Path) -> State {
    let (ok, out) = run(binary, &["show", &table.display().to_string()]);
    if !ok {
        return State::Unknown;
    }
    if out.contains("Status: The hand is over.") {
        return State::Over;
    }
    // "Status: Waiting for N (north)."
    match out.split("Waiting for ").nth(1).and_then(|rest| rest.split('(').nth(1)).and_then(|rest| rest.split(')').next()) {
        Some(seat) => State::ToMove(seat.to_string()),
        None => State::Unknown,
    }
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
    let mut waiting = Vec::new();
    for (board, side, file) in &tables {
        match state(&manifest.binary, &dir.join("tables").join(file)) {
            State::Over => {}
            State::ToMove(seat) => waiting.push(format!(
                "{}-{side}: {seat} to move; to restart that player, use prompts/{}-{side}-{seat}.txt",
                board_name(*board),
                board_name(*board)
            )),
            State::Unknown => waiting.push(format!("{}-{side}: unreadable", board_name(*board))),
        }
    }
    println!("{} of {} tables finished", tables.len() - waiting.len(), tables.len());
    for line in waiting {
        println!("{line}");
    }
}

/// `text-game result` of a table, or `None` if it is not over.
fn result(binary: &str, table: &Path) -> Option<Value> {
    let (ok, out) = run(binary, &["result", &table.display().to_string()]);
    if ok { serde_json::from_str(&out).ok() } else { None }
}

/// A result as the side that the players are on sees it: the score and the
/// contract.
struct Seen {
    score: i32,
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
    Seen { score: number("ns_score"), contract }
}

/// A finished table, scored against the robots' baseline on its board.
struct Scored {
    board: usize,
    side: String,
    table: Value,
    baseline: Value,
}

/// A standard error as a report writes it: none for a single value.
fn error_text(error: f64) -> String {
    if error.is_nan() { "n/a".to_string() } else { format!("{error:.2}") }
}

/// The mean of `values` and its standard error.
fn mean_and_error(values: &[f64]) -> (f64, f64) {
    let n = values.len() as f64;
    let mean = values.iter().sum::<f64>() / n;
    let error = if values.len() > 1 { (values.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / (n - 1.0)).sqrt() / n.sqrt() } else { f64::NAN };
    (mean, error)
}

fn event(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let board = options.board.as_deref().unwrap_or_else(|| die("event needs --board"));
    let index: usize = board.strip_prefix('b').and_then(|n| n.parse().ok()).unwrap_or_else(|| die("--board must be a board name such as b001"));
    if index == 0 || index > manifest.boards.len() || board != board_name(index) {
        die(format!("unknown board {board}"));
    }
    let side = options.side.as_deref().unwrap_or_else(|| die("event needs --side"));
    if !manifest.sides.iter().any(|s| s == side) { die(format!("side {side} is not in this run")); }
    let seat = options.seat.as_deref().unwrap_or_else(|| die("event needs --seat"));
    if !side_seats(side).contains(&seat) { die(format!("seat {seat} is not on side {side}")); }
    let kind = options.kind.as_deref().unwrap_or_else(|| die("event needs --kind"));
    if !["start", "timeout", "command-error"].contains(&kind) { die(format!("unknown event kind {kind}")); }
    let row = json!({
        "board": board, "side": side, "seat": seat, "kind": kind,
        "detail": options.detail.as_deref().unwrap_or(""),
        "unix_seconds": std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap_or_default().as_secs(),
    });
    use std::io::Write;
    let mut file = std::fs::OpenOptions::new().create(true).append(true).open(dir.join("technical.jsonl")).unwrap_or_else(|e| die(e));
    writeln!(file, "{row}").unwrap_or_else(|e| die(e));
}

fn score(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let tables = tables(&manifest);
    // Every table, then each board's baseline once, which all its sides
    // share, read in parallel.
    let files: Vec<PathBuf> = tables
        .iter()
        .map(|(_, _, file)| dir.join("tables").join(file))
        .chain((1..=manifest.boards.len()).map(|board| dir.join("baseline").join(format!("{}.json", board_name(board)))))
        .collect();
    let next = AtomicUsize::new(0);
    let results: Mutex<Vec<Option<Value>>> = Mutex::new(vec![None; files.len()]);
    let workers = std::thread::available_parallelism().map_or(1, |n| n.get()).min(files.len());
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| loop {
                let k = next.fetch_add(1, Ordering::SeqCst);
                let Some(file) = files.get(k) else { break };
                let value = result(&manifest.binary, file);
                results.lock().unwrap()[k] = value;
            });
        }
    });
    let mut results = results.into_inner().unwrap();
    let baselines = results.split_off(tables.len());
    let found: Vec<(usize, Scored)> = tables
        .iter()
        .zip(results)
        .enumerate()
        .filter_map(|(k, ((board, side, _), table))| {
            let baseline = baselines[board - 1].clone()?;
            Some((k, Scored { board: *board, side: side.clone(), table: table?, baseline }))
        })
        .collect();
    if found.is_empty() {
        die("no finished tables");
    }
    let mut lines = String::new();
    let mut by_board = std::collections::BTreeMap::<usize, (f64, usize)>::new();
    let mut by_side = [(0, 0), (0, 0)];
    let mut report = format!("# {}\n\n", manifest.label);
    report += &format!(
        "{} of {} tables finished. System {}, advice {}{}{}.\n\n",
        found.len(),
        tables.len(),
        manifest.system,
        manifest.advice,
        manifest.harness.as_ref().map_or(String::new(), |h| format!(", run by {h}")),
        manifest.commit.as_ref().map_or(String::new(), |c| format!(", commit {c}")),
    );
    report += "| board | side | players | robots | IMPs |\n|---|---|---|---|---|\n";
    for (_, scored) in &found {
        let north_south = scored.side == "ns";
        let (a, b) = (seen(&scored.table, north_south), seen(&scored.baseline, north_south));
        let imps = robot::knowledge::imps(a.score - b.score);
        let deal = by_board.entry(scored.board).or_default();
        deal.0 += f64::from(imps);
        deal.1 += 1;
        let slot = &mut by_side[usize::from(!north_south)];
        slot.0 += imps;
        slot.1 += 1;
        report += &format!("| {} | {} | {} | {} | {:+} |\n", board_name(scored.board), scored.side, a.contract, b.contract, imps);
        lines += &json!({
            "board": board_name(scored.board), "seed": manifest.boards[scored.board - 1], "label": manifest.label,
            "side": scored.side, "imps": imps, "players": scored.table, "robots": scored.baseline,
        })
        .to_string();
        lines.push('\n');
    }
    // A deal counts for the team only when every side has finished it.
    let deal_scores: Vec<f64> = by_board.values().filter(|(_, sides)| *sides == manifest.sides.len()).map(|(imps, _)| *imps).collect();
    let skipped = by_board.len() - deal_scores.len();
    if deal_scores.is_empty() {
        die("no deal has every side finished");
    }
    let (mean, error) = mean_and_error(&deal_scores);
    report += &format!(
        "\n**Total {:+} IMPs** for the team over {} deals ({} tables): {mean:+.2} a deal, standard error {}.\n\n",
        deal_scores.iter().sum::<f64>() as i32,
        deal_scores.len(),
        deal_scores.len() * manifest.sides.len(),
        error_text(error)
    );
    if skipped > 0 {
        report += &format!("{skipped} deals with a table unfinished are left out of that total and its average.\n\n");
    }
    for (name, (imps, tables)) in ["North-South", "East-West"].iter().zip(by_side) {
        if tables > 0 {
            report += &format!("- {name}: {imps:+} IMPs over {tables} tables\n");
        }
    }
    let technical = dir.join("technical.jsonl");
    if technical.exists() {
        let text = std::fs::read_to_string(&technical).unwrap_or_else(|e| die(e));
        let mut counts = [0usize; 3];
        let mut starts = std::collections::BTreeMap::<(String, String, String), usize>::new();
        for line in text.lines() {
            let row: Value = serde_json::from_str(line).unwrap_or_else(|e| die(format!("{}: {e}", technical.display())));
            match row["kind"].as_str().unwrap_or("") {
                "start" => {
                    counts[0] += 1;
                    let key = (
                        row["board"].as_str().unwrap_or("").to_string(),
                        row["side"].as_str().unwrap_or("").to_string(),
                        row["seat"].as_str().unwrap_or("").to_string(),
                    );
                    *starts.entry(key).or_default() += 1;
                }
                "timeout" => counts[1] += 1,
                "command-error" => counts[2] += 1,
                _ => {}
            }
        }
        let restarts: usize = starts.values().map(|n| n.saturating_sub(1)).sum();
        report += &format!("\nTechnical events recorded: {} player starts ({} restarts of an already-started seat), {} timed-out waits, and {} failed commands.\n", counts[0], restarts, counts[1], counts[2]);
    } else {
        report += "\nTechnical events were not recorded for this run.\n";
    }
    std::fs::write(dir.join("results.jsonl"), lines).unwrap_or_else(|e| die(e));
    std::fs::write(dir.join("report.md"), &report).unwrap_or_else(|e| die(e));
    print!("{report}");
}

/// The board name and IMPs of each scored table, by seed and side.
type Results = std::collections::BTreeMap<(u64, String), (String, f64)>;

/// The IMPs of each scored table of a run, by seed and side, and its label.
fn read_results(dir: &Path) -> (String, Results) {
    let file = dir.join("results.jsonl");
    let text = std::fs::read_to_string(&file).unwrap_or_else(|e| die(format!("{}: {e} (run score first)", file.display())));
    let mut label = String::new();
    let mut imps = std::collections::BTreeMap::new();
    for line in text.lines() {
        let value: Value = serde_json::from_str(line).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
        label = value["label"].as_str().unwrap_or("").to_string();
        imps.insert(
            (
                value["seed"].as_u64().unwrap_or_else(|| die(format!("{}: missing or invalid seed", file.display()))),
                value["side"].as_str().unwrap_or("").to_string(),
            ),
            (
                value["board"].as_str().unwrap_or("").to_string(),
                value["imps"].as_f64().unwrap_or(0.0),
            ),
        );
    }
    (label, imps)
}

fn compare(options: &Options) {
    if options.words.len() < 2 {
        die("compare needs two or more scored runs");
    }
    let runs: Vec<_> = options.words.iter().map(|dir| read_results(Path::new(dir))).collect();
    let common: Vec<&(u64, String)> = runs[0].1.keys().filter(|key| runs.iter().all(|(_, imps)| imps.contains_key(*key))).collect();
    if common.is_empty() {
        die("the runs have no table in common");
    }
    let mut by_seed = std::collections::BTreeMap::<u64, Vec<&(u64, String)>>::new();
    for key in &common { by_seed.entry(key.0).or_default().push(key); }
    // A deal counts only when every side that any run played of it is in common.
    let sides = common.iter().map(|key| &key.1).collect::<std::collections::BTreeSet<_>>().len();
    let skipped = by_seed.len();
    by_seed.retain(|_, keys| keys.len() == sides);
    let skipped = skipped - by_seed.len();
    if by_seed.is_empty() {
        die("no deal has every side finished in every run");
    }
    let mut report = format!("# Comparison on {} deals ({} tables) that every run finished\n\n", by_seed.len(), by_seed.len() * sides);
    if skipped > 0 {
        report += &format!("{skipped} deals with a side unfinished in some run are left out.\n\n");
    }
    report += "| seed | board | side |";
    for (label, _) in &runs {
        report += &format!(" {label} |");
    }
    report += "\n|---|---|---|";
    report += &"---|".repeat(runs.len());
    report += "\n";
    for key in common.iter().filter(|key| by_seed.contains_key(&key.0)) {
        report += &format!("| {} | {} | {} |", key.0, runs[0].1[*key].0, key.1);
        for (_, results) in &runs {
            report += &format!(" {:+} |", results[*key].1);
        }
        report += "\n";
    }
    report += "\nTeam IMPs against the robots per deal (NS + EW; standard error):\n\n";
    for (label, results) in &runs {
        let deal_scores: Vec<f64> = by_seed.values().map(|keys| keys.iter().map(|key| results[*key].1).sum()).collect();
        let (mean, error) = mean_and_error(&deal_scores);
        report += &format!("- {label}: {mean:+.2} ({})\n", error_text(error));
    }
    report += "\nDifference of each pair on the same deals, after summing NS and EW:\n\n";
    for (i, (a, ia)) in runs.iter().enumerate() {
        for (b, ib) in &runs[i + 1..] {
            let differences: Vec<f64> = by_seed.values().map(|keys| keys.iter().map(|key| ia[*key].1 - ib[*key].1).sum()).collect();
            let (mean, error) = mean_and_error(&differences);
            // Runs that differ by nothing, or always by the same, have no error.
            let verdict = if error.is_nan() || mean.abs() <= 2.0 * error { "no clear difference" } else if mean > 0.0 { "first is better" } else { "second is better" };
            report += &format!("- {a} minus {b}: {mean:+.2} IMPs a deal (standard error {}), {verdict}\n", error_text(error));
        }
    }
    print!("{report}");
    if let Some(out) = &options.out {
        std::fs::write(out, &report).unwrap_or_else(|e| die(format!("{out}: {e}")));
    }
}

fn list(options: &Options) {
    let root = options.words.first().map(PathBuf::from).unwrap_or_else(|| {
        PathBuf::from(std::env::var("HOME").unwrap_or_else(|_| die("no HOME"))).join("bridge-tournaments")
    });
    let mut dirs: Vec<PathBuf> = std::fs::read_dir(&root)
        .unwrap_or_else(|e| die(format!("{}: {e}", root.display())))
        .filter_map(|entry| Some(entry.ok()?.path()))
        .filter(|path| path.join("manifest.json").exists())
        .collect();
    dirs.sort();
    println!("| run | label | harness | boards | sides | scored |\n|---|---|---|---|---|---|");
    for dir in dirs {
        let name = dir.file_name().unwrap().to_string_lossy().into_owned();
        // One run that cannot be read hides none of the others.
        let manifest = match try_read_manifest(&dir) {
            Ok(manifest) => manifest,
            Err(e) => {
                println!("| {name} | unreadable: {e} | | | | |");
                continue;
            }
        };
        let scored = if dir.join("report.md").exists() { "report.md" } else { "no" };
        println!(
            "| {} | {} | {} | {} | {} | {} |",
            name,
            manifest.label,
            manifest.harness.as_deref().unwrap_or("?"),
            manifest.boards.len(),
            manifest.sides.join(","),
            scored
        );
    }
}

fn main() {
    let mut args = std::env::args().skip(1);
    let command = args.next().unwrap_or_else(|| die("setup, status, score, compare or list"));
    let options = Options::parse(args);
    match command.as_str() {
        "setup" => setup(&options),
        "status" => status(&options),
        "score" => score(&options),
        "event" => event(&options),
        "compare" => compare(&options),
        "list" => list(&options),
        other => die(format!("no command {other}: setup, status, event, score, compare or list")),
    }
}
