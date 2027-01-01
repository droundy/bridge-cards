# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Workspace layout

A Cargo workspace with five bridge crates, layered bottom to top, and one general-purpose crate:

- **`bridge-deck`** (repo root, `src/`): the `Card` (8 bits) and `Cards` (64-bit set) types plus hand-evaluation helpers (`HandValuation`, `PerSuit`) and the rules of a trick (`beats`, `winner_so_far`).
  `#![deny(missing_docs)]` is on, so every public item needs a doc comment.
  HTML/UTF8 rendering lives behind the optional `display-as` feature (`src/display.rs`).
- **`bridge-solver`**: a card-play solver (`Naive`, `Starting`, `Score`). It samples possible deals for the cards nobody can see.
- **`bridge-game`**: the game at a table, and everything the server needs: the model (`GameState`, `Seat`, `Seated<T>`, `Bid`, `Action`), the boards and scoring (`score`), the personas' names (`Persona`), the bidding systems' names (`BiddingSystem`), a player's `Preferences` and what the server sends each player (`TableView`).
  It has no AI and no templates but the few small `DisplayAs` impls that the orphan rule keeps with their types (a bid, a hand, an action's or a preference's `onclick`).
- **`bridge-player`**: what the players make of a game, the robots and the page of a person, all of which runs in the browser: the AI (`src/ai.rs`), the table's page (`src/page.rs`), the comparison and the booklet. It re-exports all of `bridge-game` (`pub use bridge_game::*`), and adds to its types by traits: `Robot` on `GameState` (the bidding table, what calls mean, the advice) and `Tables` on `BiddingSystem`; a persona's robot is `BridgeAi::persona`. It builds as an rlib and also as a `cdylib` for WebAssembly.
- **`abridge`**: the axum web server for the online bridge game (abridgegame.com). It depends on `bridge-game` and not on `bridge-player`, which only its build script (to write the booklets) and its tests use, so that nothing CPU-heavy can be called from it.
  `abridge/src/lib.rs` holds the tables, templates and websocket logic, and `abridge/src/axum_server.rs` holds the routes and TLS, whose certificate `rustls-acme` obtains from Let's Encrypt.
- **`wording`**: builds English sentences from pieces that know their own grammar into a `Text`, the one type of phrase, which displays as HTML, UTF8 or LaTeX through display-as.
  Quantities (`count`, `at_least`, `between`, or `5 * noun`) make their head noun and their verbs agree, so a noun phrase reads the same in any sentence; a verb (`Word::verb`) added with `+` agrees with the subject of the text before it (`partner + Word::HAS + "bid"`; a clause inside a clause goes in parentheses), `+` spaces words that would otherwise run together, `a` picks "a" or "an" when displayed, `has_only` says that a subject has promised only so many of something, or hasn't promised any, and `and`, `or` and `then` join items.
  Every function takes its pieces as `impl Into<Text>` and returns a `Text`; the only other public types are `Word` (a `const` noun or verb), `Amount` (halves, as in "6½"), and `Markup`, `Form` and `Number` for markup.
  It knows nothing about bridge, so that it can move to its own repository later; a type such as a bid or a suit implements `wording::Markup`, which has one method per format, and calls `wording::markup!` so that it multiplies into quantities and starts a text with `+` (`Suit` does, behind bridge-deck's `wording` feature, and so does `Bid`).
  A text that starts with a verb is a predicate whose verbs all agree with the subject it is added to, so a relative clause on its object, as in "has a card that is high", goes in `a`, `count` or parentheses.
  There is no `text!` macro: a text starts from a `Word`, markup, a string followed by a `Word` or `Text`, or `Text::from(...)`.

## Commands

```bash
cargo test -p bridge-deck -p bridge-solver -p bridge-game -p bridge-player -p wording   # all real tests (avoid --workspace, see below)
cargo test -p bridge-player test_sheets                        # single test by name filter
cargo run -p bridge-solver --release --bin time        # quick solver timing
cargo run -p bridge-player --release --bin text-game -- --seed 7  # play South against three robots in a terminal, as text (see TEXT-GAME.md)
./run.sh                                               # build the bridge-player wasm, then run the server on :8087
cargo run --release -p train-play-model -- --rounds 500  # more self-play for the play model; publishes it if no worse
prek run --all-files                                   # quick checks, including clippy with warnings as errors
cargo test -p abridge layout_audit -- --ignored --nocapture  # serve the layout audit, then open localhost:8099/layout-audit
```

The layout audit (`abridge/src/axum_server/tests/layout_audit.rs` and `layout-audit.html` beside it) serves tables in a range of states, from the first call to a finished hand, and the page sweeps them in a frame over 37 window sizes, with Count for me off and on and each panel open, looking for overlapping words and pictures, pages and boxes that scroll, content cut off or out of the window, words under 9px and tap targets under 24px.
It writes its findings, grouped by element, to `target/layout-audit/report.md` (beside `abridge/`, whatever `CARGO_TARGET_DIR` is) and shows them with a button that draws each one with the elements outlined; a full sweep takes about three minutes in a visible window (a hidden one throttles it).
The harness page is read on each request, so it changes without a rebuild.

Native builds on x86_64 Linux use `-C target-cpu=x86-64-v2` (`.cargo/config.toml`), for the hardware popcount that `Cards` leans on and that wasm always has, so native tests and timings are closer to the browser.
`deploy.sh`'s musl build uses it too, after checking that the host's CPU has those instructions, and uses mimalloc in place of musl's slow allocator; anything that sets `RUSTFLAGS` is unaffected.

CI (`.github/workflows/warnings.yml`) runs clippy over everything with `RUSTFLAGS=-D warnings`, so a rustc or clippy warning fails the PR.
It also runs the tests (`.github/workflows/tests.yml`): `cargo test --workspace`, after building the wasm and fetching the play model, optimised (`CARGO_PROFILE_TEST_OPT_LEVEL=2`, which keeps debug assertions) because they deal and solve many hands.  The ignored tests are not run.
`.pre-commit-config.yaml` runs the same check quickly under [prek](https://github.com/j178/prek) (`prek install` to run it on every commit); it uses `target/prek` so that its flags don't invalidate your normal build.

Benchmarks are written in each crate's `src/benches.rs` and only compiled with the crate's `benchmarks` feature.
They are run by `benchmarks/`, a separate crate with its own `[workspace]`, which has to be run from inside that directory so that its `.cargo/config.toml` (function alignment) applies.
That file repeats the root's x86-64-v2 flag beside the alignment, because Cargo uses target rustflags in place of `build.rustflags`.
`cargo bench` at the top of the repository does that for you (`benches/benchmarks.rs` runs `cargo bench` in `benchmarks/` and passes on its arguments):

```bash
cargo bench                   # every benchmark
cargo bench -- "full deal"    # groups whose names contain "full deal"
```

The runner links both the working tree and the committed `main` branch on GitHub (the `bridge-deck-main` and `bridge-solver-main` git dev-dependencies), so scaling registers every benchmark twice and reports each one against its `main` version.
When the version numbers match, scaling tells the copies apart by source: `naive@git` is `main`, and the baseline, and `naive@local` is the working tree.
`benchmarks/Cargo.lock` pins which commit of `main` is used, and `cargo bench` at the top runs `cargo update` in `benchmarks/` first, so the baseline is always the current `main` (a failed update, say offline, only warns).
Running `cargo bench` inside `benchmarks/` itself skips the update.
The runner is kept out of the main workspace so that the server and robot still build when GitHub's `main` lacks the `benchmarks` feature, and because the second `bridge-deck` and `bridge-solver` would make `cargo update -p bridge-deck` ambiguous.

The robot has benchmarks too, in `bridge-player/src/benches.rs` behind its own `benchmarks` feature, in the group "play decision": for each stage of the play, from 13 tricks left to 2, it hands `choose_play` (what the browser calls), `EnsemblePlay` with and without replaying the auction, and a player of any legal card a set of situations that are made the same every time (`bridge-player/src/situations.rs`): a seeded deal, bid to a contract by the robot in one of its systems, played part of the way by random legal plays, kept as the game's JSON.
Sixteen situations in a row cover the four roles (declarer playing their own hand, declarer playing the dummy's, each defender) at each of the four places in a trick.
It reports the time and the loss of each candidate's choices beside it, for the stages with 8 or fewer tricks left: a card is valued by the tricks it wins with best play by everyone when all hands are known, averaged over an ensemble of the two hidden hands that fit the auction, the suits shown out of and the play so far (the same ensemble for every candidate and version), and the loss is the best card's value less the chosen card's.
That is a yardstick and not a measure of play (best play with every hand known is not how anyone plays, the robot cannot see the hidden hands, and a player who chooses by a similar ensemble does well by it), so only differences between players and versions mean anything.
It is slow, mostly the working out of the values.
`PLAY_BENCH_SITUATIONS=n` makes each stage that many situations, and `PLAY_BENCH_REFERENCE=replayed` narrows the reference ensemble to the deals that the robot would have bid the auction with (`Hidden::closest_to_the_auction`, which keeps those that make every call and then those that miss fewest).

`bridge-player` registers a `bidding` group (`bridge-player/src/ai/benches.rs`) that times building each bidding system's table, finding what auctions mean, choosing bids and writing the booklet; it runs from the working tree only, because `main` has no `benchmarks` feature on `bridge-player` to compare with, so compare against numbers saved from before a change.
Inputs must have the same type in both versions, so they are plain integers.
`Cards`, `Suit` and `Starting` convert to and from them with `into_for_bench` and `from_for_bench`.
Keep that encoding the same in every version.
Scaling keeps only the newest version's inputs, so both versions are handed the same cards.
Don't use `#[scaling::bench_scaling]` on the solver.
It picks its own sizes with no upper limit, and solver cost is exponential in the number of cards, so it ends up in calls that take hours.
List explicit `sizes(..)` instead.

`abridge` embeds `bridge-player/pkg/bridge_player.js` and `bridge-player/pkg/bridge_player_bg.wasm` with `include_bytes!`.
That directory is gitignored and only exists after you run `wasm-pack build --target web --no-typescript --release` in `bridge-player/`, which `run.sh` does.
Until it exists, any build of `abridge` (including `cargo test --workspace`) fails.
It needs wasm-pack 0.15.1 or newer, the version CI pins: older ones bundle a `wasm-opt` that fails with "Only 1 table definition allowed in MVP", so `run.sh` and `deploy.sh` check first (`check-wasm-pack.sh`).
After starting the server, open `http://localhost:8087/random`.

`deploy.sh` builds a static musl binary and copies it to the production host over scp.
`systemd/` restarts the service whenever that binary changes, so running `deploy.sh` ships to production immediately.

## Architecture

**The server sends each player their view of the table; the browser draws it, in wasm.** Keep CPU-heavy work off the server: saying what the calls mean and giving the hint can take seconds the first time an auction is reached, so it is done in the browser, as the robots are.
Each table is a `GameState<WsSender>` kept in a `DashMap` (`TableMap` in `abridge/src/lib.rs`).
On every change, `send_player_updates` sends each connected seat a `bridge_game::TableView` as JSON (`{"table": …}`, `table_view` in `lib.rs`): the game as that seat may see it (`GameState::seen_by`, without the cards of the hands it cannot see, which `a_page_needs_no_hand_that_its_player_cannot_see` checks draws the same), its preferences, and who is in the call and whether the robots or Bid for me are on.
The page hands it to a worker (`abridge/src/table-worker.js`), which draws it with the `TablePage` template (`bridge-player/src/page.rs` and its templates in `bridge-player/src/page/`) in the robot's wasm (`table_page`), and the page replaces `#table-state` with the HTML. The server's page has no table: the worker draws the first one too, from what the websocket is sent when it opens, and then the page does what needs the table (starting the robots the tab had).
The settings (⚙) are a `<details id="settings">` in the page, which the page keeps open across redraws as it does every `details[id]`. A player's own choices are a `Preferences` (`bridge-game/src/preferences.rs`, its cookie in `abridge/src/preferences.rs`): kept in the browser in one cookie, `preferences` (there are no accounts), read into the connection when its websocket opens, and drawn into the page (the robots' pictures, and `data-bell` and `data-notices` on the board for the page's script). A setting sends one `Preference` (`{"Preference": …}`, which renders its own `onclick` as an `Action` does), and the server changes the connection's, redraws that page and sends back `{"preferences": …}`, the cookie for the page to keep. Count for me is a personal preference that also updates the counting indicator visible at the table. The bidding system belongs to the table and is chosen in the auction area. Only the player's picture is kept by the page itself (`video.js`), which moves its part of the settings into each new page so that a camera preview carries on.
Clickable elements come from `impl DisplayAs<HTML> for Action`, which outputs an `onclick="send_message('<json Action>')"` attribute.
Clicks send JSON `Action`s back, and `ws_connected` validates and applies them.
A player changes their own name in a `<dialog>` outside `#main` (which a redraw would replace halfway through typing), and the server keeps names trimmed and at most `MAX_NAME` characters (`clean_name`), whether they come from an `Action::Name` or the cookie.
The page rings a bell, and can say in a browser notification, when it becomes the player's turn (`note_turn` in `player-page.html`): the server marks `.board` with `data-my-turn="bid"` or `"play"` when it is the player's turn, the page rings only when that is new, and says so in a notification only when the page is hidden or unfocused and the browser has allowed it, which it is asked, once, at the player's first click or key press (a page that asks when it loads is not trusted).
While the player is away and it is their turn the tab's title says so (`mark_title`).
The bell is one kept `Audio` that the page plays silently on its first click or key press, so that the browser lets it ring later.

**The robot runs in a browser, not on the server.** The player page's Robots button starts a worker (`abridge/src/robot-worker.js`, given the websocket's address in its query) that loads the wasm build of `bridge-player` and opens `/<table>/<seat>/robot/ws`, so the page and any call on it stay free while the robots think.
That connection becomes `GameState.ai`.
When it is the turn of a seat with no human connected, the server sends the worker the `serde_json` of `GameState`.
Connections and conventions are `#[serde(skip)]`, so the worker receives every hand.
The worker calls `choose_play` (`#[wasm_bindgen]` in `bridge-player/src/ai.rs`) and sends the resulting `Action` back like any player, taking at least a second over each so that the others can follow.
Seats with no human get `PlayerName::Robot` only while an AI connection is open, named for a persona: the page draws a cast when its robots are turned on and keeps it for the tab (`sessionStorage`, `robots <path>`), the robot websocket passes it as `?cast=N`, and `Persona::cast` seats four different personas from it, Perfect Percy (the plain robot) among those who can sit, so that a seat keeps its persona until the robots are turned off. `choose_play` plays for the seat whose turn it is as the persona its name says (`robot_to_act` in `bridge-player/src/compare/people.rs`). Every seat has a square tile, in or out of a call, and a robot's shows its persona's picture in the theme the player chose (`AVATAR_THEMES` in `axum_server.rs`, one folder each under `abridge/src/avatars/`, 256×256 WebP squares named by `Persona::file_name`, served at `/avatars/{theme}/{file}.webp`), the theme being one of the player's `Preferences` (the themes are `bridge_game::THEMES`, and their pictures `AVATAR_THEMES` in abridge).
The page reloads when its own websocket is lost, so the tab (`sessionStorage`, `robots <path>`) remembers that it has the robots and starts them again; the worker itself reconnects when its websocket is lost, and tells the page when it cannot go on (the table has closed), which stops the robots like the button does, by `terminate()`.
Only one connection is the table's `ai`, the latest.

**After a hand, the browser compares it with other tables.** A finished hand's page holds the game as JSON, and `player-page.html` offers to show how others did with the last hand, even after a redeal.
A worker (`abridge/src/compare-worker.js`) loads the robot's wasm and asks `bridge_player::Comparison` (`bridge-player/src/compare.rs` and `compare.html`) for the HTML, so the server does none of the work.
It shows the player's table in a list by score with six others, and any table's system, auction and play to step through.
Above the list it says how the player's table did against the others as a club scores it (`Standing` in `compare/people.rs`): the tables beaten and tied, the share of the matchpoints, and the IMPs won or lost against the others' average score.
The page has the worker score every finished hand this way as soon as it is done, for a running score over the table's hands, shown only inside that panel, since a table of friends may not want a score on show: a blob that only Rust reads and writes (`compare/running.rs`, `Comparison::scored`), which the page keeps for the tab.
Twelve personas sit there (`bridge-game/src/persona.rs`, and how they play in `bridge-player/src/compare/people.rs`), such as Daring Dana and Timid Tim, whose names say how they bid, each always bidding with the same aggression (`Convention::with_aggression`), in six pairs that each sit once each way.
Each persona likes each system by a number, and a table bids the one that its four players together like best, whatever the player's table bids: all four bid the same one, since a bidder would misread opponents who bid another.
They play the cards by `LoosePlay` (`fitted_play.rs`), which draws each card from the softmax of the play model's scores, in tricks, at a temperature.
The worker plays the tables one at a time (`Comparison::another_table`), so that it can answer clicks meanwhile, and shows them once they are all done, in a second or so; the rows keep their numbers, by which the page asks for them.
With the play model the robot is deterministic, and who sits where and the cards they draw come from a seed of the deal, so everyone sees the same.
The panel is outside `#main`, which the server replaces, and its clicks call `show_robots`, never `send_message`.
Code that runs there must not read the clock, which panics in wasm, as `GameState::new` does; only a browser shows that, since the tests are native.
The server sends `bridge_player.js`, the wasm and the workers with entity tags, so a browser fetches each once per deployment.

**`text-game` is the web page without a browser**, for a person or an AI to play and find bugs in the advice and the play (`bridge-player/src/bin/text-game.rs`, with its guide in `TEXT-GAME.md`). It prints `bidding_advice` as plain text (`--advice html` has the page's HTML snippet; `short`, `hover`, which has only the tooltips of the calls made and of every legal call, and `none` show less), and the rest as compact plain text to save an AI's tokens: the auction (with what each call shows, from `bid_convention` stripped of its tags, except under `--advice none`), the hands, the tricks and the legal calls or cards. A table is a seed, a board (`--board`, which gives the vulnerability, and by default the board of the seed's deal, `datagen::board_of_deal`, whose dealer is the seed's) and the moves so far, which every command plays again (the robots' moves are saved, so they are not chosen twice), so that several agents can play one hand a command at a time; a seed gives a hand that shows a bug again.

**Video is the one thing the browsers do themselves.** The players at a table can see and hear each other, each browser sending straight to each of the others (WebRTC, a mesh), so there is no media server.
`abridge/src/video.js` does the calls, and `abridge/src/video.rs` only says who is in a call and passes along what the browsers tell each other, as JSON over each seat's websocket (the page tells it from the HTML by its leading `{`).
These messages ask the robot nothing, and only joining or leaving redraws the pages (`send_player_pages`), for the tiles.
A seat may send only so much in signals (`video::BURST`, `PER_SECOND`), so that it cannot fill another's queue; the browsers say again what is dropped.

*Who is in the call.* A connection's place in the call is kept with its sender (`WsSender`), so closing it, or another connection taking the seat, ends it.
Anyone can take a seat, so a browser connects only to the people who were in the call when its player joined and those the player has since allowed; a person is a hash of a secret the tab keeps, so a reconnect is not asked about again.
Of two browsers, the earlier joiner makes the offers.
Not dropping out matters most, so the connections don't depend on the websocket: they are kept by a hash of a second secret that lasts as long as the call, carry on while the server has lost one of them (30 s), and are matched up again afterwards; only Leave, or closing the tab, says goodbye and ends one at once.
During a call a lost websocket is replaced in place, since reloading would end the call.

*Sound and pictures.* Hearing each other matters most: sound has priority and is sent redundantly where the browser can, and the picture is a small square (`video.js` has the numbers).
The sound plays from `<audio>` elements outside `#main` that never move.
Each of the others has a mute button, for a noisy microphone, remembered for the page by the person (not the call).
Whoever is speaking is highlighted: the others from the audio levels that come with their sound, and the player's own microphone by an `AnalyserNode` (never route the others' sound through Web Audio, which would stop echo cancellation). "Hide video" keeps the sound, and asks the others to stop sending pictures; it lasts until the player leaves the call or reloads the page, and is never remembered, so that nobody is left wondering where the pictures went.
A player can zoom in on their own picture (1 to 3 times) with a slider in the bar; the camera is not asked to, so it works in every browser, and each browser tells the others the number as a signal (`zoom`, clamped when it arrives) and they scale the picture in their pages with the CSS variable `--zoom` on the tile.
A camera button in the bar keeps a 128-pixel JPEG of the picture as zoomed (in `localStorage`, `video photo`), which is each player's avatar for as long as their camera is off or they are not in the call.
The server does not keep it: the browser sends it (`Request::Photo`, about 3 to 6 kB, and only a short `data:image/jpeg;base64,` URL passes, `video::valid_photo`) whenever its socket opens or it is taken, and the server only passes it on to the other pages at the table (`{"video":"photo"}`, by seat, `relay_photo`), in the call or not.
All it remembers is a flag for each seat, `has_photo`, so that it can draw an `absent` tile for the seat on a page that is not in the call.
Someone who arrives has seen none, so the server asks the seats with a picture to send theirs again (`{"video":"resend"}`), and a seat that is taken or left is passed on as having none.
A `camera` flag with the other state, sent to each peer, says when the camera is off, which the page shows by the class `off` on the tile.

*Tiles.* The page draws them: `SeatTile` (`bridge-player/src/page/seat-tile.html`) opens each hand in `player.html` with a `figure.seattile` that holds the player's name (a player changes their own in the settings, which open the name dialog) and an icon for where there is no picture, followed by the `div.cards` that holds the rest of the hand.
Every seat has a tile for the player's own seat (`mine`), and while the page is in the call, one for every other seat: `peer` for a seat in the call, `robot` for a robot's, and `absent` for someone who is not in the call or an empty seat.
Redrawing replaces the tiles, so `video.js` keeps what must outlast it (the `<video>`, the box of buttons, the mute buttons) and `show_tile` moves them into the new tile of each seat after every update; it reads nothing but the tile's `data-seat`.
The controls are made again only when what they show has changed.
The tile at a player's own seat has the way in to the call, and a prompt is where someone asks to be let in; once in, a player's own switches and leave button are in a bar fixed along the bottom of the window (the page keeps room under it), as round buttons in the style of a video call, with Google's Material Symbols as icons (Apache License 2.0, as the paths in `ICONS`).

*The relay.* `abridge/src/relay.rs` is a STUN and TURN server (the `turn` crate) for browsers that can't reach each other, on UDP port 3478 and ports 49152–50151, which the host's firewall has to allow.
It starts with `--domain`, at the domain's address, or with `--relay-ip`; without it (as in `run.sh`) calls work only where browsers can reach each other directly.
The `turn` crate sends wherever a client asks, so the relay's sockets are wrapped to refuse private and loopback addresses (unless `--relay-ip` is itself private, for trying it out).
Cameras need https or `localhost`.

**Boards fix the dealer and who is vulnerable.** `GameState.board` (serialized, so that the robot tab sees it; a game saved without one is on board 1) fixes `dealer` (`dealer_of_board`: N, E, S, W in turn) and the vulnerability (`Vulnerability::of_board`, the standard cycle of 16) in `bridge-game/src/vulnerability.rs`.
A new table starts at a random board (`GameState::new`; `GameState::on_board(n)` is for tests that need a given dealer, as South deals board 3), and `redeal` moves on to the next board.
`bridge_game::score::score` and `score_times` are the one scorer, and take whether the declaring side is vulnerable; the table's page shows who is vulnerable ("N–S vulnerable") above the auction, without the board number, and `Comparison` scores every row by the board's vulnerability.
The robots' judgement scores our contracts and theirs by who is vulnerable, and nothing else in it changes: a table reads an auction without knowing who sits where, so it knows the vulnerability by side of the auction (`Vulnerable`: the dealer's side and the other), and `Tables::table_at` keeps a table for each of the four, built from the one with nobody vulnerable (`Convention::at`), each with meanings of its own, since the judgement's calls mean other hands at another vulnerability. `Robot::table` is the one for the game's board, and everything that bids or reads a game's auction (the robot, the advice, the descriptions, the play) goes through it; the advice names the vulnerability only where it changes the robot's call, against the table with nobody vulnerable (`Convention::nobody_vulnerable`). The team match bids and scores each deal at its board's vulnerability (`datagen::board_of_deal`), and the ignored test `measure_games_and_saves` counts each side's games and saves against the opponents' game at each vulnerability.
Each seed of a tournament's board set is on the board of its place in the set, counted from 1 whatever `--offset` is (`tournament setup` gives it to `text-game new --board`), so its IMPs include vulnerable boards. `tournament persona` plays a run with one of the comparison's personas in both of the pair's seats (`Persona::robot`, which bids the run's system with the persona's aggression at each board's vulnerability), several times with other luck in the cards, and `score` and `compare` also give matchpoints.

**Bidding conventions are patterns over the auction.** `bids_string` writes the auction as tokens such as `P 1C X 2N XX`, and an entry's `Auctions` (`bridge-player/src/ai/auction.rs`) are written in that notation with a few regex-like parts (`^(P )*1N [PX] 2C$`, classes such as `[CD]`, `.` and `..?` for any call, `.*` for any calls, and `(a|b)` groups).
`Auctions::new` reads it into patterns of call sets that match a `&[Bid]` directly, with no regex crate, and panics on anything it does not understand, so a typo shows up as soon as a table is built.
A convention set is a table (`Convention::Ordered`) of entries, each with its `Auctions`.
An entry holds min/max `HandValuation` bounds (`Simple`), or several `Fit`s whose bounds can carry `ShapeRule`s such as "spades at least as long as hearts" or balanced (`Rule`), plus a `Forcing` level that only says what the bid means.
The table's order is the robot's preference: `ConventionalBid` bids the first entry that matches a legal bid and fits the hand.
Every entry that matches a bid describes it, so a later entry for the same bid is a fallback, and partner learns the hull of them all; `Forced`, `Explore` and `Judged` entries are defaults, used only when no other entry matches.
Natural bids and slams are the judgement's.
A `Judged` entry owns conventions of its own, `options`, each an ordinary entry (its name, auctions and what it asks of a hand) with what the judgement scores it as (`compete::Scored`: the contract it leaves, a slam after cue bids, a penalty double, or an ask, by what each answer leads to), and bids one only when that beats passing and everything else it weighs. The asks (`compete::asking::options`, and `cue::asks` in a cue auction), the slams after cue bids (`cue::slams`) and the penalty double are such options; an ask (`asking::Asking`) finds its own trumps, since the notation cannot say "a suit that both of us have bid". Partner's answers belong to the ask (`Ask::fits`), not to the table.
The judgement weighs the bids after our side's redouble too, and the table's own entries decide the redouble, the pass that defends and the penalty doubles of the escape.
`Convention::sheets()` builds the house convention set.
It is long and generated programmatically, and was written for the most forcing bid that fits to win and then the highest, so `most_forcing_then_highest` sorts it into that order.
It has no fallbacks (no two of its entries describe the same bid, which `sheets_entries_do_not_overlap` checks), so in that order it bids as it did before tables were read in order.
`Convention::sayc()` and `Convention::two_over_one()` (`bridge-player/src/ai/sayc.rs`) are separate sets built by one function and written in preference order, following the ACBL SAYC booklet.
They have their own notrump structure, and share the strong 2C, preempt and splinter blocks, each sorted the Sheets way, and the judgement's conventions with `sheets()` through the `add_*` helpers in `ai.rs`.
Their natural games and slams are the judgement's, as are the asks for aces (Blackwood, and Gerber in SAYC and 2/1, `compete/asking.rs`), which it weighs by what partner's answer would tell it. In a game force with no eight-card fit known, the `Convention::Explore` entry (`bridge-player/src/ai/explore.rs`) bids the cheapest natural bid that is true of the hand, so that skipping a bid denies it: a raise that makes eight trumps, a suit one longer than shown, or a new suit of four, below 3NT except a raise. Then come the table's other exploring entries, such as new suits over a major.
Where the booklet is specific the table agrees with it, as in the single raise (6–10 dummy points) and the limit raise (10–11, 10–12 in 2/1), which comes first and so takes the 10; where it leaves a call to the player's judgement, the call is meant to be the judgement's.
Raises count suit high card points in the raised suit (`HandValuation::shcp_in`, SHCP; `shcp2` is twice those of the longest suit, with the half kept).
The test `sayc_has_no_holes` checks that in seeded auctions no robot passes a forcing bid for want of a bid, and that every call's meaning covers the hand that made it.
A table's `GameState.system` (`BiddingSystem`, serialized so the robot tab sees it) picks which set the robots bid by and the bid descriptions explain; it starts as SAYC (`BiddingSystem::default`), and players change it with `Action::SetSystem` before the first bid.
The ignored test `dump_auctions` writes seeded auctions to diff a change to the conventions against the old ones.
The same conventions power the bid descriptions shown to humans (`bid_convention`, `bid_understood2`) and the bidding advice (`Robot::bidding_advice`, `bridge-player/src/ai/advice.rs`), which puts each bound and shape rule into words with `wording` and suggests the bid the robot would make, found with the same `Convention::first_fit` that `ConventionalBid` bids by, so it never disagrees with the robot.
It says whether a judged bid beats passing and never by how many IMPs, since a player cannot use the numbers, and lists passing as its own "Pass:" line.
The judgement is not a convention that a player knows by name, so `JUDGEMENT` calls have no name in the advice or the hover text, except an invitation (`Situation::invitation_by`, "Invites 3NT", with what partner needs) and a penalty double.
Its "Possible contracts" view (`advice/contracts.rs`) gives the judgement's chance of each game and slam over partner's dealt hands, a game weighed against passing, a small slam against the game and a grand against the small slam, as the judgement weighs them, and after the suggested bid, the high card points with which the judgement has partner bid it; a slam line of the judgement's is also weighed against the contract below it, an invitation says what partner needs to go on, and the line on passing names the contract that passing would leave.
Everything the advice knows about the other hands is in `Shown`, the place for a better estimate later.

**The bidding booklet is written from the same tables.** `bridge_player::Booklet` (`bridge-player/src/ai/booklet.rs`, with the template `booklet.html` beside it and the modules `walk`, `notation` and `page` under `booklet/`) is one HTML page for a `BiddingSystem`, for learning the system and for looking up an auction.
Nothing is simulated: `walk` follows the table from the first call through every call that a `Simple` or `Rule` entry or the judgement (`walk::judged`) describes, and a player the table has nothing for passes.
What a call means is a `Meaning`, from either.
There is a chapter for each kind of opening bid and a page for each stage of the auction after it (`Stage`: responses, opener's rebid and so on), because a page for each auction made a file far too big.
A page is a table with a `Row` for the calls that mean the same and show the same hand, and auctions that differ only in their suits are written once with letters, as in "1X – 1Y – 2Y" (`Slot`, `write`, `written`, `merged`).
The hands are put into words by the advice's `describe`.
Of the judgement's conventions the pages show those whose auctions say where they are made (Gerber, 2NT over partner's weak two and opener's answers to it), each marked as bid by a hand that expects to gain by it, and its direct major raises that invite game among the responses; the ones for any auction (4NT, the penalty double, `Auctions::say_only_the_last_call`) and the asks and slams that end a cue auction are left to the explanations.
What cannot be said of one bid at a time is said by the table itself: `Convention::explain` gives a table an `Explanation` (a title and paragraphs), such as `compete::asking::explanation()`, which says how the asks for aces work, and the booklet prints `Convention::explanations()`, then a section on the judgement's invitations (`invites`: what partner needs to go on from 1NT–2NT and from a raise to 2M). abridge serves it at `/booklet/{system}` (the slugs are `BiddingSystem::slug`) as a static string that its build script (`abridge/build.rs`) wrote with `bridge_player::booklet`, all three at once (about 16 s unoptimised, as build scripts are compiled), and the player's page links to it.
To look at one, `BOOKLET_DIR=$PWD/target/booklets cargo test -p bridge-player --release write_booklets -- --ignored` writes all three.

**Card play** is by the play model that self-play learned (`ModelPlay` in `bridge-player/src/ai/fitted_play.rs`), which scores each card it could play from what its player can see and plays the highest, without searching; its opening lead is the first of `likely_opening_leads`.
Its weights are not in git: `bridge-player/play-model.txt` names a release asset, which `fetch-play-model.sh` puts in `bridge-player/src/ai/play_model.bin` for the build to include, and `deploy.sh` refuses to ship without them.
A build without them plays as `RandomPlay` (`ai.rs`) does, which searches with `bridge_solver::Naive`, with more sampling as fewer tricks remain, and leads by the heuristic `opening_lead`.
`EnsemblePlay` (`bridge-player/src/ai/ensemble.rs`) is a second player that `choose_play` does not use, so it and the code that only it needs (`Hidden`, `PlayoutPlay`, `Unseen`, `CallMatcher`) are compiled only for tests and the `benchmarks` feature: `Hidden` deals the cards that are not in sight to the two hidden hands again and again, keeping the deals that agree with their sizes, the suits they have shown out of, and what the auction showed of each hand (`Convention::shown_bounds`, the bounds of each bid's table entry).
`EnsemblePlay::replaying_the_auction` narrows that further to the deals with which the robot would have made each hidden hand's calls (`Convention::bid_for`, about 1 ms a deal), or that miss fewest, since people do not bid as the robot does.
`EnsemblePlay` plays the card whose double-dummy value, averaged over those deals, is best, with `RandomPlay` for the stages with more than 7 tricks left.
The opening lead is made before the dummy is seen, so `Unseen` (`bridge-player/src/ai/opening_lead.rs`) deals all three other hands.
`likely_opening_leads` orders the leads from the hand and the auction alone, by weights on a few features of each card that are fitted to double-dummy results: the ignored tests `collect_opening_lead_data` (writes JSON lines to `OPENING_LEAD_DATA`, CPU-heavy, all cores), `fit_opening_lead_weights` (prints the weights to paste into `NOTRUMP_WEIGHTS` and `SUIT_WEIGHTS`) and `report_opening_leads` (against the robot's `opening_lead`, scored on held-out deals).
`EnsemblePlay` solves only the likeliest few of those leads.

**A points formula for bidding** (`bridge-player/src/ai/points_formula.rs`) gives the chance that a contract makes from a count that a player can make at the table: the declaring side's high-card points, from one seat's hand and partner's, and the parts that `WEIGHTS` weighs (at our suit, the seat's own hand as its suit high card points in trumps, `shcp_in` before rounding: its short suits and ½ off for each point of its honours outside trumps that are not protected; then partner's trumps beyond three, and any side suit that the calls have shown partner to have at most one card of; against theirs, a stack of their trumps), against a line for each contract, through the normal curve.
It is kept this short for a player to learn, and reads of partner only what a player can estimate or the auction tends to tell, so the two partners count a contract differently; a longer count, `SLAM_WEIGHTS`, which also takes off, at a suit, partner's honours that are not protected, and the suits in which neither hand has the ace (or, at a suit, a void), is for slams (`bridge-player/slam-model.md` says how it is fitted and changed), where there is time to go suit by suit.
The sheet (`Sheet`, also the booklet's last section for the systems with a judgement) prints it as thresholds, from 4 tricks up, and one row of chances from 0% to 100%, and the bidder weighs exactly what it prints.
The count needs partner's whole hand, so a seat that cannot see it counts each hand partner may hold and averages the chances; the sheet also gives a player an approximation for when partner has shown nothing (`fit_points_formula` measures it).
The competitive judgement (`bridge-player/src/ai/compete.rs`, the `Judged` entry of every system, named "Judgement") and the advice bid and explain by it.
What a seat knows from the calls is `Knowledge` (`bridge-player/src/ai/knowledge.rs`, with `score` and `imps`): tables bound an opening by `lhcp`, a raise by `shcp_in` and most else by `hcp`, and each bound stays in its own count.
The judgement deals partner's hand 200 times (`compete::DEALT`) from the cards the seat does not hold, with the opponents', to fit what the calls have shown (`Situation::partners`), and averages its chances over them; it weighs passing, and natural bids in a suit or in notrump up to game or of a slam, only the calls whose `Judged` entry is their default, so that when its first choice means something else, it makes the best of the rest.
It weighs once somebody has bid: passing leaves the opponents' contract, or partner's (scored with its overtricks, and taking the same tricks as a bid in its strain), doubled where the double would stay (theirs, or when the pass ends the auction).
Slams have a count and lines of their own (`SLAM_WEIGHTS`, `slam_threshold`): the judgement gives one no chance with more quick losers than it can spare against anything partner's calls allow (`fewest_quick_losers`), weighs only those it expects to make (`compete::SLAM_HOPE`), by lines fitted to double dummy from before the opening lead, to count on good defence, and weighs a small slam by what it gains over the game in its strain and a grand over the small slam, on the same tricks.
A contract above game that stands is counted by both counts.
Over partner's forcing bid it weighs only games and slams, and where it may not pass (that, or a pass that would end the auction against them) and would rather, it bids one that makes more often than not or leaves the call to the table; over a forcing bid, when nothing in the table fits, the robot makes the judgement's best bid below game rather than pass (`Situation::forced_bid`, the last step of `Convention::choose`).
It comes last in every table, after Sheets' sort, and places games and slams in uncontested auctions as in competitive ones.
It counts the opponents' contract without its overtricks and a failing game of ours as doubled once they have shown strength (`score_judged_entries` scores both undoubled and with every contract two or more down doubled).
What each bid means is read from the auction dealt 1,000 times (`compete::SEATS`), once for the auction and knowing none of the seat's cards (`Situation::public`), all four hands fitting what the calls have shown: the seat's hands in those deals, each weighed against partner's hands in the first 200, with which the judgement makes it (`Situation::making`).
A judged bid shows its length and the fewest to the most high-card points of those hands, and the judgement makes a bid only with a hand whose points are among theirs (`Situation::choose`), so that the bounds hold every hand that makes it.
When its bid stands after a pass, partner responds by the judgement too (`Kind::Respond`), passing or raising up to game: the responder deals the bidder's hand from the cards it does not hold, keeps those with which the judgement makes the bid (dealing more while they are fewer than `ENOUGH`, and keeping all of them when the bid shows only its length), and counts from its own seat with each of them opposite, their lengths giving the fit.
A raise short of game of partner's contract, when partner's bid was not judged, invites (`compete/invites.rs`): partner goes on to game with at least the median own count (`points_formula::own_count`: its suit high card points in the suit, unrounded, or at notrump its high-card points) of the hands its calls have shown, and the judgement weighs the raise as that answer would leave it; a raise to 4NT invites 6NT the same way, a raise of partner's weak two or three invites nothing, and no other bid invites.
It charges `compete::CAUTION` IMPs (3, a field of the table's `Judged` entry) against a contract of ours that goes down, so that the robots go down less than IMPs alone would have them.
A bolder or more careful bidder is a table `Convention::with_aggression` (`bridge-player/src/ai/aggression.rs`), which counts its hand for a number of points too many or too few, apart for bids in a suit and in notrump.
The number is continuous: the judgement adds it to its count of our contracts, and the entries, which compare whole points, take half a point as one point with half of all hands, as a hash of the cards says.
Only the bidder's choices change, so its openings and raises still mean what the system says; the comparison's personas bid by it, and the ignored test `match_aggressions` plays such bidders against the usual ones.
`Judged { told: true }` (off in every system; `Convention::judgement`) judges instead against one partner as the calls have told it (`points_formula/people.rs`, `Told`: the means of partner's points and suit lengths when the three unseen hands are dealt to fit every shown range, a judged bid by the mean and standard deviation of the points of the hands that make it (`Situation::points`), whose mean ± one SD is the probable range that the hover text and advice show (`Situation::probable`); an invitation is accepted with the upper half of partner's hands, counted at ±√(2/π) of the SD of partner's points), counted by the count for people with lines of its own (`TOLD`, fitted by `count_partner_as_told`), which counts a point for each trump beyond two in the hand that holds them, partner's or an opponent's, in place of its short suits (`SHAPE`), half a point for partner's at a slam (`SLAM_TRUMP`), partner's short suits once shown, and partner's unshown aces by the chance (partner's points − 3)/(missing points − 9) (`Told::ace_chance`); the advice does this count for the judgement's suggested bid and the points sheet prints its thresholds ("Counting from the auction"); `match_told_against_dealt` plays it against the dealt judgement, and `explain_told_partings` prints why the two part.
Sheets leaves its 1NT-2NT and major limit raises to these invitations where the next opponent passes, and keeps its inverted minor raise, which opener may answer with 3NT.
The formula's lines go from 4 tricks up, and on down by each column's lowest spacing, so the judgement sees going down several.
A replay of an auction (`ensemble::Replay`) checks a judged call only by what it shows, since replaying the judgement would deal hands for every deal tried.
The data come from `bid-data --double-dummy` (`bridge-player/src/ai/datagen.rs`): each deal is bid by its system's table and all twenty contracts (four declarers, five strains) are solved double dummy; none of it is committed.
`bid-data --resolve FILE` solves a file's deals again from before the opening lead, with no lead chosen; the slam lines are fitted to such deals, the training part of 80,000 of the published ones (`dd-best-lead-80k.jsonl.gz` on the same release, which `datagen::best_lead_records` reads), leaving out our slams that the quick losers forbid, and `the_slam_lines_are_the_fit_of_the_published_best_lead_data` checks them (`fit_slam_lines` prints them again).
The tests read it through `datagen::records`: the files that `TRICKS_DATA` names, or else 100,000 deals published on the `tricks-data` release, downloaded once into `target/tricks-data` and checked by their SHA-256.
The test `the_formula_is_the_fit_of_the_published_data` (`points_formula/fit.rs`) fails when the formula's tables are not the maximum-likelihood fit of those deals; the ignored test `fit_points_formula` fits them again and prints them, the weights left free and what each part is worth to the fit, so that a change to the formula is weighed by refitting; `score_points_formula`, `score_two_stage_formula` and `score_judged_entries` score it on the test deals.

## Conventions worth knowing

- Silence a lint with `#[expect(lint, reason = "...")]`, never `#[allow]`, so that the attribute is reported once it stops being needed.
- `Card` encoding is `offset = rank + 16 * suit`, with rank 2–14 (ace = 14) and suits ordered Clubs < Diamonds < Hearts < Spades.
  `Cards` is a `u64` bitset over those offsets, so set operations (`+`, `-`, `&`, `in_suit`) are single bit operations.
- `Seat` is `South=0, West=1, North=2, East=3`. `Seat + n` wraps modulo 4 and `next()` moves clockwise. Index per-seat data with `Seated<T>`, not raw arrays.
- `bridge_solver::Starting.hands` are ordered relative to the **leader of the current trick**, not by `Seat`. `GameState::starting()` does the rotation.
- HTML templates use `display-as` with `[% ... %]` delimiters, for example `#[with_template("[%" "%]" "player.html")]`.
  The template files sit next to the Rust source that names them, and the code inside the delimiters is Rust.
  Templates and `style.css` are compiled into the binary, so you must rebuild to see changes.
- `clean_tables` wakes at the next expiry or in 10 minutes, whichever comes first.
  It wakes waiting lobbies once per batch of expired tables.
  It closes a table once nothing has happened there for an hour, or for 10 minutes when nobody is sitting at it, and tells any tabs still connected (close code 4000) not to reconnect.
  Anything a player or the robot does, and every connect or disconnect, counts as activity (`GameState::touch`).
