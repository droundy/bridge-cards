# Playing text-game (for AI players)

`text-game` is a bridge game against robots whose output is the web page's HTML snippets. Your job is to play and report anything wrong in the **bidding advice, bid meanings (tooltips) or the robots' play**: advice that contradicts your hand, a tooltip that contradicts its bid, an illegal move, a crash.

Build: `cargo build --release -p robot --bin text-game` → `target/release/text-game`.

## Alone (you are South, or `--seat east` etc.)

`text-game [--seed N] [--system sheets|sayc|two-over-one] [--seat SEAT]` prompts on stdin: `Your call:` or `Your card:` (or `Card from N's hand:` when you are declarer: you play dummy's cards too). One answer per line; `q` quits.

Calls are `P`, `X`, `XX`, `1C`, `2H`, `3N` or `3NT` (suits `C D H S`); cards are rank then suit: `AS`, `TH` (or `10H`), `4C`.

## As a team (by default South and North; East and West are robots)

Two agents, one table file, one command at a time:

```
text-game new  t.json --seed 7 --system sayc     # once; add --humans ew to be East-West
text-game show t.json --seat north --wait        # blocks until it is north's move
text-game act  t.json --seat north 1H            # prints the new view (add --after N, from the status line, to be safe to retry)
```

`--humans` is `ns` (default), `ew`, `all` (four agents, two teams, no robots), `none` (robots only: `new` plays the whole hand, and `show t.json` with no `--seat` shows it; `text-game --humans none --hands 20` does it without a file) or seats like `north,east`; seats not named are robots, and `--seat` must be one of the people. The last line of every output is `<div class="status">`: `It is your move…`, `Waiting for …` or `The hand is over.` Only `act` when it is your move. Keep to your own seat: the table file holds every hand, and so does the seed in the header, so this is on trust. Keep tables outside the repository (say `/tmp/t.json`); `act` also leaves a `.lock` file beside it.

## Reading the output

- `<div class="advice">`: the robot's advice for your call. `Suggested:` is what it would bid, and it explains each bid by the points formula.
- `<div class="bidboard">`: one `<button>` per legal call; `<span class="tooltip">` inside is what that call means.
- The auction table's `tooltip` spans say what each call so far shows.
- `<div class="hand" id="north">` etc.: a suit is a span with class `spades`, `hearts`, `diamonds` or `clubs`; cards with class `playable` are the ones you may play. Dummy's hand appears once the opening lead is made.
- `<div class="history">` lists the tricks so far; `<div class="error">` is a refused move or a robot fault.

## Reproducing

The header `Deal N` names the seed: `--seed N` deals the same hands (and shows them to anyone who looks). Quote the seed, the auction and the advice text when you report something.
