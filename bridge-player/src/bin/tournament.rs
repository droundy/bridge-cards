//! Sets up, checks and scores a tournament of AI players at `text-game`
//! tables, so that models can be compared on the same boards.
//!
//! ```text
//! tournament setup  RUN --label LABEL [--boards N] [--offset N] [--sides ns,ew]
//!                       [--system SYSTEM] [--advice full|html|short|hover|none] [--binary PATH]
//!                       [--boards-file FILE] [--harness NAME] [--force]
//! tournament status RUN
//! tournament score  RUN
//! tournament event  RUN --board BNNN --side ns|ew --seat SEAT --kind start|timeout|command-error [--detail TEXT]
//! tournament compare RUN RUN... [--out FILE]
//! tournament list   [ROOT]
//! tournament persona RUN --persona NAME [--replays N] [--temperature T] [setup's flags]
//! ```
//!
//! A tournament has each player pair (two players of one model and setting)
//! play against the robots, and not against each other, since a player costs
//! tokens.  On each board the pair plays both sides, North-South in one table
//! and East-West in another, and each result is scored in IMPs against what
//! the robots score for that side on the board when they play alone.  Each
//! seed of `tournament/boards-v1.txt` has the vulnerability of its own place
//! in the file, counted from 1 whatever `--offset` is (`text-game new
//! --board`), so that IMPs are won and lost on vulnerable boards too, and the
//! boards after an offset are the ones that a longer run would have played.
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
//! **`persona`** sets up a run, plays it and scores it with one of the robots
//! with names (`bridge_player::Persona`) as both players of the pair, each bidding
//! the run's system and playing the cards a little loosely.  It plays every
//! table `--replays` times (8 by default) with other luck in the cards, and a
//! table's IMPs are the average of its replays; the report also says how much
//! the replays differ.
//!
//! **`compare`** puts scored runs on the same boards side by side, with the
//! difference of each pair of players on the tables that they all finished,
//! so that the difficulty of a board cancels, and prints it as markdown.  It
//! also ranks the runs and the robots by matchpoints among themselves, which
//! count how often one does better than another, whatever the difference.
//!
//! **`list`** names the tournaments in a directory (by default
//! `~/bridge-tournaments`, where `setup` is meant to put them, so that every
//! tool that runs one finds the others' results) and their progress.
use serde::{Deserialize, Serialize};
use bridge_player::Seat;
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
    /// Which meaning of `advice` this is: before 2, `full` was the page's HTML
    /// snippet, which is `html` now that `full` is plain text.
    #[serde(default)]
    format: u32,
    /// The sides that the pair plays, `ns` and `ew`.
    sides: Vec<String>,
    binary: String,
    commit: Option<String>,
    /// What ran the players, such as `codex` or `claude-code`.
    #[serde(default)]
    harness: Option<String>,
    /// The seed of each board, from the first.
    boards: Vec<u64>,
    /// The robot that played the pair's seats, if a persona did.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    persona: Option<PersonaRun>,
}

/// How a persona played a run.
#[derive(Serialize, Deserialize)]
struct PersonaRun {
    name: String,
    /// How many times each table was played.
    replays: usize,
    /// How loosely it played the cards (`bridge_player::Persona::TEMPERATURE`).
    temperature: f64,
}

/// The `format` that `setup` writes.
const FORMAT: u32 = 2;

impl Manifest {
    /// The advice that the players saw, as `--advice` names it today.
    fn advice_shown(&self) -> &str {
        if self.format < 2 && self.advice == "full" { "html" } else { &self.advice }
    }

    /// How many times each table was played: once by people.
    fn replays(&self) -> usize {
        self.persona.as_ref().map_or(1, |persona| persona.replays)
    }
}

fn die(message: impl std::fmt::Display) -> ! {
    eprintln!("tournament: {message}");
    std::process::exit(1)
}

/// The seats of a side, `ns` or `ew`.
fn side_seats(side: &str) -> [Seat; 2] {
    match side {
        "ns" => [Seat::South, Seat::North],
        "ew" => [Seat::West, Seat::East],
        other => die(format!("no side {other}: ns or ew")),
    }
}

fn capitalised(text: &str) -> String {
    let mut chars = text.chars();
    chars.next().map(|c| c.to_uppercase().chain(chars).collect()).unwrap_or_default()
}

/// `job` done to each of `items` on every core, the results in the order of
/// `items`.
fn in_parallel<T: Sync, R: Send>(items: &[T], job: impl Fn(&T) -> R + Sync) -> Vec<R> {
    let next = AtomicUsize::new(0);
    let results: Mutex<Vec<Option<R>>> = Mutex::new(items.iter().map(|_| None).collect());
    let workers = std::thread::available_parallelism().map_or(1, |n| n.get()).min(items.len());
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| loop {
                let k = next.fetch_add(1, Ordering::SeqCst);
                let Some(item) = items.get(k) else { break };
                let result = job(item);
                results.lock().unwrap()[k] = Some(result);
            });
        }
    });
    results.into_inner().unwrap().into_iter().map(|r| r.expect("every item is done")).collect()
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
    persona: Option<String>,
    replays: Option<usize>,
    temperature: Option<f64>,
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
                "--persona" => options.persona = Some(value()),
                "--replays" => options.replays = Some(number(value()).max(1)),
                "--temperature" => {
                    // As `text-game new` checks it, so that setup does not fail
                    // half way.
                    let text = value();
                    let temperature = text.parse().ok().filter(|t: &f64| t.is_finite() && *t >= 0.0);
                    options.temperature = Some(temperature.unwrap_or_else(|| die(format!("{arg} is a number from 0, not {text}"))));
                }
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

/// The file of the table of board number `index` played by `side`, the
/// first time or, as personas do, the `replay`th from 1.
fn table_file(index: usize, side: &str, replay: usize) -> String {
    let again = if replay > 1 { format!("-r{replay}") } else { String::new() };
    format!("{}-{side}{again}.json", board_name(index))
}

/// A flag's value, which the command needs.
fn need<'a>(value: &'a Option<String>, flag: &str) -> &'a str {
    value.as_deref().unwrap_or_else(|| die(format!("this command needs {flag}")))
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

/// `tournament persona`: a run that a persona plays, set up and scored.
fn persona(mut options: Options) {
    let name = bridge_player::Persona::named(need(&options.persona, "--persona")).unwrap_or_else(|e| die(e)).first_name().to_lowercase();
    options.label.get_or_insert_with(|| format!("persona-{name}"));
    options.harness.get_or_insert_with(|| "robot".to_string());
    options.advice = Some("none".to_string());
    let played = PersonaRun { name, replays: options.replays.unwrap_or(8), temperature: options.temperature.unwrap_or(bridge_player::Persona::TEMPERATURE) };
    setup(&options, Some(played));
    score(&options);
}

/// Makes the tables of a run, which `persona` plays to their ends if there
/// is one, and otherwise the prompts of those who are to play them.
fn setup(options: &Options, persona: Option<PersonaRun>) {
    let dir = options.run_dir();
    if dir.join("manifest.json").exists() && !options.force {
        die(format!("{} has a tournament already (--force replaces it)", dir.display()));
    }
    let sides: Vec<String> = options.sides.as_deref().unwrap_or("ns,ew").split(',').map(str::to_lowercase).collect();
    for side in &sides {
        side_seats(side);
    }
    let label = need(&options.label, "--label, who the players are (such as haiku-high)").to_string();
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
    let offset = options.offset.unwrap_or(0);
    let seeds: Vec<u64> = text
        .lines()
        .filter(|line| !line.trim().is_empty() && !line.starts_with('#'))
        .map(|line| line.trim().parse().unwrap_or_else(|_| die(format!("not a seed: {line}"))))
        .skip(offset)
        .take(options.boards.unwrap_or(8))
        .collect();
    if seeds.is_empty() {
        die("no boards");
    }
    // A run that is replaced starts over: what the old one scored and recorded
    // must not pass for the new one's.
    for old in ["results.jsonl", "report.md", "technical.jsonl"] {
        let file = dir.join(old);
        match std::fs::remove_file(&file) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => die(format!("{}: {e}", file.display())),
            _ => {}
        }
    }
    for sub in ["tables", "baseline", "prompts"] {
        std::fs::create_dir_all(dir.join(sub)).unwrap_or_else(|e| die(e));
    }
    let commit = Command::new("git").args(["rev-parse", "--short", "HEAD"]).output().ok().filter(|o| o.status.success()).map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());
    let manifest = Manifest { label, system, advice, format: FORMAT, sides, binary, commit, harness: options.harness.clone(), boards: seeds, persona };
    let Manifest { label, system, advice, binary, .. } = &manifest;
    // Every table of the run, the robots' baseline of each board and a table
    // for each side, made in parallel.
    let mut made: Vec<Vec<String>> = Vec::new();
    for (i, seed) in manifest.boards.iter().enumerate() {
        let name = board_name(i + 1);
        let baseline = dir.join("baseline").join(format!("{name}.json")).display().to_string();
        // A seed has the vulnerability of its place in the board set, not of
        // its place in this run, so that IMPs are on vulnerable boards too
        // and a run that starts later in the set agrees with a longer one.
        let number = (offset + i + 1).to_string();
        // `text-game new` of the table in `file`, with `humans` in its seats.
        let new = |file: &str, humans: &str| ["new", file, "--seed", &seed.to_string(), "--board", &number, "--system", system, "--humans", humans].map(String::from).to_vec();
        made.push([new(&baseline, "none"), vec!["--force".to_string()]].concat());
        for side in &manifest.sides {
            for replay in 1..=manifest.replays() {
                let table = dir.join("tables").join(table_file(i + 1, side, replay)).display().to_string();
                let mut args = new(&table, side);
                args.extend(["--advice".to_string(), advice.to_string()]);
                for seat in side_seats(side) {
                    args.extend(["--player".to_string(), format!("{}={label}", seat.long_name())]);
                }
                if let Some(PersonaRun { name, temperature, .. }) = &manifest.persona {
                    args.extend(["--persona", name, "--replay", &replay.to_string(), "--temperature", &temperature.to_string()].map(String::from));
                }
                args.push("--force".to_string());
                made.push(args);
            }
        }
    }
    for (ok, out) in in_parallel(&made, |args| run(binary, &args.iter().map(String::as_str).collect::<Vec<_>>())) {
        if !ok {
            die(format!("text-game new failed: {out}"));
        }
    }
    if !baseline_has_play_model(&dir) {
        die(format!(
            "{binary} was built without the robots' play model, and its robots play the cards otherwise: \
             run ./fetch-play-model.sh, then `touch bridge-player/src/ai/play_model.bin` (cargo may not notice an older file), and build it again"
        ));
    }
    std::fs::write(dir.join("manifest.json"), serde_json::to_string_pretty(&manifest).unwrap()).unwrap_or_else(|e| die(e));
    let (boards, tables) = (manifest.boards.len(), tables(&manifest).len());
    match &manifest.persona {
        Some(persona) => println!("{boards} boards, {tables} tables played {} times by {} in {}", persona.replays, persona.name, dir.display()),
        None => {
            write_prompts(&dir, &manifest);
            println!("{boards} boards, {tables} tables and {} prompts in {}", tables * 2, dir.display());
        }
    }
}

/// Whether the robots of a run had the play model, as its first baseline
/// says, which `text-game` writes there.
fn baseline_has_play_model(dir: &Path) -> bool {
    let table = std::fs::read_to_string(dir.join("baseline").join(format!("{}.json", board_name(1))));
    table.ok().and_then(|text| serde_json::from_str::<Value>(&text).ok()).is_some_and(|table| table["play_model"] == true)
}

/// Writes the prompt of each player of a run.
fn write_prompts(dir: &Path, manifest: &Manifest) {
    let tournament = std::env::current_exe().unwrap_or_else(|e| die(e.to_string())).display().to_string();
    for (board, side) in tables(manifest) {
        let name = board_name(board);
        let table = dir.join("tables").join(table_file(board, &side, 1)).display().to_string();
        let info = TableInfo { side: &side, board: &name, run: dir, tournament: &tournament, binary: &manifest.binary, table: &table, advice: &manifest.advice };
        for seat in side_seats(&side) {
            let file = dir.join("prompts").join(format!("{name}-{side}-{}.txt", seat.long_name()));
            std::fs::write(&file, prompt(seat, &info)).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
        }
    }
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
fn prompt(seat: Seat, info: &TableInfo) -> String {
    let TableInfo { side, board, run, tournament, binary, table, advice } = *info;
    let friend = (seat + 2).long_name();
    PROMPT
        .replace("{SEAT}", &seat.long_name().to_uppercase())
        .replace("{PARTNER}", &format!(", partner of {} (a second agent)", friend.to_uppercase()))
        .replace("{OPPONENTS}", if seat.is_north_south() { "robots East and West" } else { "robots North and South" })
        .replace(
            "{ADVICE}",
            match advice {
                "full" => " then advice (the robot's suggestion, with a table of the other bids; just a hint),",
                "html" => " then advice as HTML (the robot's suggestion; just a hint),",
                "short" => " then a line of advice (the robot's suggestion; just a hint),",
                "hover" => " then what each legal call would mean,",
                _ => "",
            },
        )
        .replace(
            "{FEEDBACK}",
            match advice {
                "none" => "",
                "hover" => ", then one line on whether what the calls would mean helped or misled you on this hand (say which call, if one did)",
                _ => ", then one line on whether the advice helped, was neutral or misled you on this hand (say which call, if it misled)",
            },
        )
        .replace("{DUMMY}", &format!("{}'s", capitalised(friend)))
        .replace("{BIN}", binary)
        .replace("{TOURNAMENT}", tournament)
        .replace("{TABLE}", table)
        .replace("{RUN}", &run.display().to_string())
        .replace("{BOARD}", board)
        .replace("{SIDE}", side)
        .replace("{seat}", seat.long_name())
}

/// The names of the tables of the run, board by board and side by side.
fn tables(manifest: &Manifest) -> Vec<(usize, String)> {
    (1..=manifest.boards.len()).flat_map(|i| manifest.sides.iter().map(move |side| (i, side.clone()))).collect()
}

fn status(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let tables = tables(&manifest);
    let results = in_parallel(&tables, |(board, side)| result(&manifest.binary, &dir.join("tables").join(table_file(*board, side, 1))));
    let mut waiting = Vec::new();
    for ((board, side), result) in tables.iter().zip(results) {
        let name = board_name(*board);
        match result {
            Some(result) if result["over"] == true => {}
            Some(result) => {
                let seat = result["to_move"].as_str().unwrap_or("?");
                waiting.push(format!("{name}-{side}: {seat} to move; to restart that player, use prompts/{name}-{side}-{seat}.txt"));
            }
            None => waiting.push(format!("{name}-{side}: unreadable")),
        }
    }
    println!("{} of {} tables finished", tables.len() - waiting.len(), tables.len());
    for line in waiting {
        println!("{line}");
    }
}

/// `text-game result` of a table: the result of a finished hand or, with
/// `"over": false`, whose move it is; `None` if the table cannot be read.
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
    let score = result["ns_score"].as_i64().unwrap_or(0) as i32 * if north_south { 1 } else { -1 };
    let contract = match result["contract"].as_object() {
        Some(c) => format!(
            "{} {} {}t {:+}",
            c["bid"].as_str().unwrap_or("?"),
            c["declarer"].as_str().unwrap_or("?"),
            c["tricks"],
            score
        ),
        None => "passed out".to_string(),
    };
    Seen { score, contract }
}

/// A finished table, scored against the robots' baseline on its board.
struct Scored {
    board: usize,
    side: String,
    /// The table each time that it was played.
    tables: Vec<Value>,
    baseline: Value,
}

/// A standard error as a report writes it: none for a single value.
fn error_text(error: f64) -> String {
    if error.is_nan() { "n/a".to_string() } else { format!("{error:.2}") }
}

/// The average of `values`.
fn average(values: &[f64]) -> f64 {
    values.iter().sum::<f64>() / values.len() as f64
}

/// The variance of what `values` are drawn from: none for a single value.
fn variance(values: &[f64]) -> f64 {
    let mean = average(values);
    if values.len() > 1 { values.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / (values.len() - 1) as f64 } else { f64::NAN }
}

/// The mean of `values` and its standard error.
fn mean_and_error(values: &[f64]) -> (f64, f64) {
    (average(values), (variance(values) / values.len() as f64).sqrt())
}

/// The matchpoints of an entry with `scores` at a table, one for each time
/// that it played it, against another with `others`: 1 for each that scores
/// more, and ½ for the same, on average over every pair of the two.
fn matchpoints(scores: &[i32], others: &[i32]) -> f64 {
    let points = |a: i32, b: i32| match a.cmp(&b) {
        std::cmp::Ordering::Greater => 1.0,
        std::cmp::Ordering::Equal => 0.5,
        std::cmp::Ordering::Less => 0.0,
    };
    let all: Vec<f64> = scores.iter().flat_map(|&a| others.iter().map(move |&b| points(a, b))).collect();
    average(&all)
}

fn event(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let board = need(&options.board, "--board");
    let index: usize = board.strip_prefix('b').and_then(|n| n.parse().ok()).unwrap_or_else(|| die("--board must be a board name such as b001"));
    if index == 0 || index > manifest.boards.len() || board != board_name(index) {
        die(format!("unknown board {board}"));
    }
    let side = need(&options.side, "--side");
    if !manifest.sides.iter().any(|s| s == side) {
        die(format!("side {side} is not in this run"));
    }
    let seat = need(&options.seat, "--seat");
    if !side_seats(side).iter().any(|s| s.long_name() == seat) {
        die(format!("seat {seat} is not on side {side}"));
    }
    let kind = need(&options.kind, "--kind");
    if !["start", "timeout", "command-error"].contains(&kind) {
        die(format!("unknown event kind {kind}"));
    }
    let row = json!({
        "board": board, "side": side, "seat": seat, "kind": kind,
        "detail": options.detail.as_deref().unwrap_or(""),
        "unix_seconds": std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap_or_default().as_secs(),
    });
    use std::io::Write;
    let mut file = std::fs::OpenOptions::new().create(true).append(true).open(dir.join("technical.jsonl")).unwrap_or_else(|e| die(e));
    // One write for the whole line, so that players recording at once cannot
    // interleave their records (`writeln!` may write the newline apart).
    file.write_all(format!("{row}\n").as_bytes()).unwrap_or_else(|e| die(e));
}

fn score(options: &Options) {
    let dir = options.run_dir();
    let manifest = read_manifest(&dir);
    let tables = tables(&manifest);
    // Every table, then each board's baseline once, which all its sides
    // share, read in parallel.
    let files: Vec<PathBuf> = tables
        .iter()
        .flat_map(|(board, side)| (1..=manifest.replays()).map(|replay| dir.join("tables").join(table_file(*board, side, replay))))
        .chain((1..=manifest.boards.len()).map(|board| dir.join("baseline").join(format!("{}.json", board_name(board)))))
        .collect();
    let mut results: Vec<Option<Value>> = in_parallel(&files, |file| result(&manifest.binary, file).filter(|r| r["over"] == true));
    let baselines = results.split_off(tables.len() * manifest.replays());
    let found: Vec<Scored> = tables
        .iter()
        .zip(results.chunks(manifest.replays()))
        .filter_map(|((board, side), played)| {
            Some(Scored { board: *board, side: side.clone(), tables: played.iter().cloned().collect::<Option<_>>()?, baseline: baselines[board - 1].clone()? })
        })
        .collect();
    if found.is_empty() {
        die("no finished tables");
    }
    let mut lines = String::new();
    // For each side of each board, the IMPs of each replay and the
    // matchpoints against the robots.
    let mut by_board = std::collections::BTreeMap::<usize, Vec<(Vec<i32>, f64)>>::new();
    let mut by_side = [(0.0, 0), (0.0, 0)];
    let mut report = format!("# {}\n\n", manifest.label);
    report += &format!(
        "{} of {} tables finished. System {}, advice {}{}{}.\n\n",
        found.len(),
        tables.len(),
        manifest.system,
        manifest.advice_shown(),
        manifest.harness.as_ref().map_or(String::new(), |h| format!(", run by {h}")),
        manifest.commit.as_ref().map_or(String::new(), |c| format!(", commit {c}")),
    );
    report += "| board | side | players | robots | IMPs |\n|---|---|---|---|---|\n";
    for scored in &found {
        let north_south = scored.side == "ns";
        let b = seen(&scored.baseline, north_south);
        let played: Vec<Seen> = scored.tables.iter().map(|table| seen(table, north_south)).collect();
        let each: Vec<i32> = played.iter().map(|a| bridge_player::knowledge::imps(a.score - b.score)).collect();
        let imps = f64::from(each.iter().sum::<i32>()) / each.len() as f64;
        let scores: Vec<i32> = played.iter().map(|a| a.score).collect();
        let slot = &mut by_side[usize::from(!north_south)];
        slot.0 += imps;
        slot.1 += 1;
        report += &format!("| {} | {} | {} | {} | {} |\n", board_name(scored.board), scored.side, contracts(&played), b.contract, imps_text(imps));
        let mut line = json!({
            "board": board_name(scored.board), "seed": manifest.boards[scored.board - 1], "label": manifest.label,
            "side": scored.side, "imps": if each.len() > 1 { json!(imps) } else { json!(each[0]) },
            "players": scored.tables[0], "robots": scored.baseline,
        });
        if each.len() > 1 {
            line["replays"] = json!(each);
            line["scores"] = json!(scores);
        }
        lines += &line.to_string();
        lines.push('\n');
        by_board.entry(scored.board).or_default().push((each, matchpoints(&scores, &[b.score])));
    }
    // A deal counts for the team only when every side has finished it.
    let complete: Vec<&Vec<(Vec<i32>, f64)>> = by_board.values().filter(|sides| sides.len() == manifest.sides.len()).collect();
    // Each deal's IMPs in each replay, summed over the sides, and on average.
    let deals: Vec<Vec<f64>> = complete.iter().map(|sides| (0..manifest.replays()).map(|k| sides.iter().map(|(each, _)| f64::from(each[k])).sum()).collect()).collect();
    let deal_scores: Vec<f64> = deals.iter().map(|deal| average(deal)).collect();
    let skipped = by_board.len() - deal_scores.len();
    if deal_scores.is_empty() {
        die("no deal has every side finished");
    }
    let (mean, error) = mean_and_error(&deal_scores);
    report += &format!(
        "\n**Total {} IMPs** for the team over {} deals ({} tables): {mean:+.2} a deal, standard error {}.\n\n",
        imps_text(deal_scores.iter().sum::<f64>()),
        deal_scores.len(),
        deal_scores.len() * manifest.sides.len(),
        error_text(error)
    );
    let (points, error) = mean_and_error(&complete.iter().map(|sides| average(&sides.iter().map(|(_, points)| *points).collect::<Vec<_>>())).collect::<Vec<_>>());
    report += &format!(
        "**Matchpoints against the robots {:.1}%**, standard error {}: 1 for each table that scores more than the robots there, and ½ for the same.\n\n",
        100.0 * points,
        error_text(100.0 * error)
    );
    if skipped > 0 {
        report += &format!("{skipped} deals with a table unfinished are left out of those totals and averages.\n\n");
    }
    for (name, (imps, tables)) in ["North-South", "East-West"].iter().zip(by_side) {
        if tables > 0 {
            report += &format!("- {name}: {} IMPs over {tables} tables\n", imps_text(imps));
        }
    }
    if let Some(persona) = &manifest.persona {
        report += &spread(persona, &deals);
    }
    let technical = dir.join("technical.jsonl");
    if technical.exists() {
        let text = std::fs::read_to_string(&technical).unwrap_or_else(|e| die(e));
        let (mut timeouts, mut errors) = (0, 0);
        let mut starts = std::collections::BTreeMap::<(String, String, String), usize>::new();
        for line in text.lines() {
            let row: Value = serde_json::from_str(line).unwrap_or_else(|e| die(format!("{}: {e}", technical.display())));
            match row["kind"].as_str().unwrap_or("") {
                "start" => {
                    let key = (
                        row["board"].as_str().unwrap_or("").to_string(),
                        row["side"].as_str().unwrap_or("").to_string(),
                        row["seat"].as_str().unwrap_or("").to_string(),
                    );
                    *starts.entry(key).or_default() += 1;
                }
                "timeout" => timeouts += 1,
                "command-error" => errors += 1,
                _ => {}
            }
        }
        let launches: usize = starts.values().sum();
        let restarts = launches - starts.len();
        report += &format!("\nTechnical events recorded: {launches} player starts ({restarts} restarts of an already-started seat), {timeouts} timed-out waits, and {errors} failed commands.\n");
    } else {
        report += "\nTechnical events were not recorded for this run.\n";
    }
    std::fs::write(dir.join("results.jsonl"), lines).unwrap_or_else(|e| die(e));
    std::fs::write(dir.join("report.md"), &report).unwrap_or_else(|e| die(e));
    print!("{report}");
}

/// IMPs as a report writes them: whole, or for an average to a hundredth.
fn imps_text(imps: f64) -> String {
    if imps.fract() == 0.0 { format!("{imps:+.0}") } else { format!("{imps:+.2}") }
}

/// The contracts of a table each time that it was `played`, the commonest
/// first, with how often each came if they differ.
fn contracts(played: &[Seen]) -> String {
    let mut counts: Vec<(&str, usize)> = Vec::new();
    for seen in played {
        match counts.iter_mut().find(|(contract, _)| *contract == seen.contract) {
            Some((_, n)) => *n += 1,
            None => counts.push((&seen.contract, 1)),
        }
    }
    counts.sort_by_key(|&(_, n)| std::cmp::Reverse(n));
    match counts[..] {
        [(contract, _)] => contract.to_string(),
        _ => counts.iter().map(|(contract, n)| format!("{contract} ({n} of {})", played.len())).collect::<Vec<_>>().join(", "),
    }
}

/// What a report says of a persona's replays, given each deal's IMPs in each
/// of them: how much of a score is the luck of the cards it chose, since
/// it bids the same every time.
fn spread(persona: &PersonaRun, deals: &[Vec<f64>]) -> String {
    let mut text = format!("\nPlayed by the persona {}, {} times at each table, at a temperature of {}; a table's IMPs are the average.\n", persona.name, persona.replays, persona.temperature);
    if persona.replays > 1 {
        let deal = average(&deals.iter().map(|deal| variance(deal)).collect::<Vec<_>>()).sqrt();
        let runs: Vec<f64> = (0..persona.replays).map(|k| deals.iter().map(|deal| deal[k]).sum::<f64>() / deals.len() as f64).collect();
        let (least, most) = runs.iter().fold((f64::MAX, f64::MIN), |(least, most), &run| (least.min(run), most.max(run)));
        text += &format!(
            "From one replay to another, a deal's IMPs have a standard deviation of {deal:.2}, so the IMPs a deal of these {} deals played once have one of {:.2} from the play of the cards alone. The replays' own came to {least:+.2} to {most:+.2} IMPs a deal.\n",
            deals.len(),
            deal / (deals.len() as f64).sqrt()
        );
    }
    text
}

/// A scored table as `results.jsonl` has it.
struct Played {
    board: String,
    imps: f64,
    /// The score for the players' side each time that they played it.
    scores: Vec<i32>,
    /// The robots' score for the same side.
    robots: i32,
}

/// The scored tables of a run, by seed and side.
type Results = std::collections::BTreeMap<(u64, String), Played>;

/// The scored tables of a run, and its label.
fn read_results(dir: &Path) -> (String, Results) {
    let file = dir.join("results.jsonl");
    let text = std::fs::read_to_string(&file).unwrap_or_else(|e| die(format!("{}: {e} (run score first)", file.display())));
    let mut label = String::new();
    let mut results = Results::new();
    for line in text.lines() {
        let value: Value = serde_json::from_str(line).unwrap_or_else(|e| die(format!("{}: {e}", file.display())));
        label = value["label"].as_str().unwrap_or("").to_string();
        let seed = value["seed"].as_u64().unwrap_or_else(|| die(format!("{}: missing or invalid seed", file.display())));
        let side = value["side"].as_str().unwrap_or("").to_string();
        let north_south = side == "ns";
        let played = Played {
            board: value["board"].as_str().unwrap_or("").to_string(),
            imps: value["imps"].as_f64().unwrap_or(0.0),
            scores: match value["scores"].as_array() {
                Some(scores) => scores.iter().filter_map(|score| Some(score.as_i64()? as i32)).collect(),
                None => vec![seen(&value["players"], north_south).score],
            },
            robots: seen(&value["robots"], north_south).score,
        };
        results.insert((seed, side), played);
    }
    (label, results)
}

/// The sides that any run scored, the seeds of the deals of which every one of
/// those sides is a common table, and how many deals were left out.  The sides
/// come from every run's whole results, not from the common tables, so that a
/// side that no table of the runs shares still keeps a deal from counting as
/// complete.
fn complete_deals(runs: &[&Results], common: &[&(u64, String)]) -> (Vec<String>, Vec<u64>, usize) {
    let sides: Vec<String> = runs.iter().flat_map(|imps| imps.keys().map(|key| key.1.clone())).collect::<std::collections::BTreeSet<_>>().into_iter().collect();
    let mut tables = std::collections::BTreeMap::<u64, usize>::new();
    for key in common { *tables.entry(key.0).or_default() += 1; }
    let deals = tables.len();
    let seeds: Vec<u64> = tables.into_iter().filter(|&(_, n)| n == sides.len()).map(|(seed, _)| seed).collect();
    let skipped = deals - seeds.len();
    (sides, seeds, skipped)
}

/// What a run's team scored on one deal, summed over its sides.
fn deal_total(results: &Results, seed: u64, sides: &[String]) -> f64 {
    sides.iter().map(|side| results[&(seed, side.clone())].imps).sum()
}

/// The matchpoints of each run and of the robots on the deals `seeds`, as if
/// they had all played them at one club, the best first: at each table, the
/// share of the other entries that an entry beats.
fn matchpoint_ranking(runs: &[(String, Results)], seeds: &[u64], sides: &[String]) -> String {
    let robots: Vec<Vec<i32>> = seeds.iter().flat_map(|&seed| sides.iter().map(move |side| vec![runs[0].1[&(seed, side.clone())].robots])).collect();
    let scores = |results: &Results| -> Vec<Vec<i32>> { seeds.iter().flat_map(|&seed| sides.iter().map(move |side| results[&(seed, side.clone())].scores.clone())).collect() };
    let entries: Vec<(&str, Vec<Vec<i32>>)> = runs.iter().map(|(label, results)| (label.as_str(), scores(results))).chain([("robots", robots)]).collect();
    let mut ranking: Vec<(&str, f64, f64)> = Vec::new();
    for (i, (label, own)) in entries.iter().enumerate() {
        let others: Vec<&Vec<Vec<i32>>> = entries.iter().enumerate().filter(|&(j, _)| j != i).map(|(_, (_, scores))| scores).collect();
        let tables: Vec<f64> = own.iter().enumerate().map(|(t, scores)| average(&others.iter().map(|other| matchpoints(scores, &other[t])).collect::<Vec<_>>())).collect();
        let (points, error) = mean_and_error(&tables.chunks(sides.len()).map(average).collect::<Vec<_>>());
        ranking.push((label, points, error));
    }
    ranking.sort_by(|a, b| b.1.total_cmp(&a.1));
    ranking.iter().map(|(label, points, error)| format!("- {label}: {:.1}% ({})\n", 100.0 * points, error_text(100.0 * error))).collect()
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
    let (sides, seeds, skipped) = complete_deals(&runs.iter().map(|(_, imps)| imps).collect::<Vec<_>>(), &common);
    if seeds.is_empty() {
        die("no deal has every side finished in every run");
    }
    let mut report = format!("# Comparison on {} deals ({} tables) that every run finished\n\n", seeds.len(), seeds.len() * sides.len());
    if skipped > 0 {
        report += &format!("{skipped} deals with a side unfinished in some run are left out.\n\n");
    }
    // Runs from before `full` was plain text name the same advice differently.
    let advice: Vec<Option<String>> = options.words.iter().map(|dir| try_read_manifest(Path::new(dir)).ok().map(|m| m.advice_shown().to_string())).collect();
    if advice.iter().any(|a| a != &advice[0]) {
        let shown: Vec<String> = runs.iter().zip(&advice).map(|((label, _), a)| format!("{label}: {}", a.as_deref().unwrap_or("unknown"))).collect();
        report += &format!("**The runs saw different advice** ({}), so a difference may be the advice's.\n\n", shown.join(", "));
    }
    // Robots of another build, such as one without the play model, are other
    // opponents and another baseline.
    let others = seeds.iter().flat_map(|&seed| sides.iter().map(move |side| (seed, side.clone()))).filter(|key| runs.iter().any(|(_, results)| results[key].robots != runs[0].1[key].robots)).count();
    if others > 0 {
        report += &format!("**The robots' own scores differ between the runs at {others} tables**, so the runs did not all meet the same robots, and their results cannot be compared.\n\n");
    }
    report += "| seed | board | side |";
    for (label, _) in &runs {
        report += &format!(" {label} |");
    }
    report += "\n|---|---|---|";
    report += &"---|".repeat(runs.len());
    report += "\n";
    for &seed in &seeds {
        for side in &sides {
            let key = (seed, side.clone());
            report += &format!("| {seed} | {} | {side} |", runs[0].1[&key].board);
            for (_, results) in &runs {
                report += &format!(" {} |", imps_text(results[&key].imps));
            }
            report += "\n";
        }
    }
    report += "\nTeam IMPs against the robots per deal (NS + EW; standard error):\n\n";
    for (label, results) in &runs {
        let deal_scores: Vec<f64> = seeds.iter().map(|&seed| deal_total(results, seed, &sides)).collect();
        let (mean, error) = mean_and_error(&deal_scores);
        report += &format!("- {label}: {mean:+.2} ({})\n", error_text(error));
    }
    report += "\nMatchpoints among these runs and the robots, as if they had all played the boards at one club: at each table, the share of the other entries that scored less, with half for the same score (standard error across deals). They depend on who is compared.\n\n";
    report += &matchpoint_ranking(&runs, &seeds, &sides);
    report += "\nDifference of each pair on the same deals, after summing NS and EW:\n\n";
    for (i, (a, ia)) in runs.iter().enumerate() {
        for (b, ib) in &runs[i + 1..] {
            let differences: Vec<f64> = seeds.iter().map(|&seed| deal_total(ia, seed, &sides) - deal_total(ib, seed, &sides)).collect();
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

/// The commands, for a message that names them.
const COMMANDS: &str = "setup, status, event, score, compare, list or persona";

fn main() {
    let mut args = std::env::args().skip(1);
    let command = args.next().unwrap_or_else(|| die(COMMANDS));
    let options = Options::parse(args);
    match command.as_str() {
        "setup" => setup(&options, None),
        "persona" => persona(options),
        "status" => status(&options),
        "score" => score(&options),
        "event" => event(&options),
        "compare" => compare(&options),
        "list" => list(&options),
        other => die(format!("no command {other}: {COMMANDS}")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn results(tables: &[(u64, &str)]) -> Results {
        tables.iter().map(|&(seed, side)| ((seed, side.to_string()), Played { board: String::new(), imps: 0.0, scores: vec![0], robots: 0 })).collect()
    }

    #[test]
    fn matchpoints_count_who_scores_more() {
        assert_eq!([1.0, 0.5, 0.0], [620, 420, 170].map(|score| matchpoints(&[score], &[420])));
        // Of the four pairs of replays, three are won and one is tied.
        assert_eq!(0.875, matchpoints(&[620, 170], &[170, 140]));
    }

    #[test]
    fn a_side_that_no_table_shares_keeps_a_deal_from_counting() {
        // Both runs finished NS on boards 1 and 2, but A finished only EW on
        // board 1 and B only EW on board 2, so no EW table is common.
        let a = results(&[(1, "ns"), (2, "ns"), (1, "ew")]);
        let b = results(&[(1, "ns"), (2, "ns"), (2, "ew")]);
        let common: Vec<&(u64, String)> = a.keys().filter(|key| b.contains_key(*key)).collect();
        let (sides, seeds, skipped) = complete_deals(&[&a, &b], &common);
        assert_eq!(sides, ["ew", "ns"]);
        assert!(seeds.is_empty());
        assert_eq!(skipped, 2);
    }

    #[test]
    fn deals_with_every_side_in_common_count() {
        let a = results(&[(1, "ns"), (1, "ew"), (2, "ns")]);
        let b = results(&[(1, "ns"), (1, "ew"), (2, "ns"), (2, "ew")]);
        let common: Vec<&(u64, String)> = a.keys().filter(|key| b.contains_key(*key)).collect();
        let (sides, seeds, skipped) = complete_deals(&[&a, &b], &common);
        assert_eq!((sides.len(), seeds, skipped), (2, vec![1], 1));
    }
}
