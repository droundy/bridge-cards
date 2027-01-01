# Playing text-game (for AI players)

`text-game` is a bridge game against robots. The advice and the rest (auction, hands, play) are plain text. Your job is to play and report anything wrong in the **bidding advice, bid meanings (tooltips) or the robots' play**: advice that contradicts your hand, a tooltip that contradicts its bid, an illegal move, a crash.

Build: `cargo build --release -p bridge-player --bin text-game` → `target/release/text-game`.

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

`--humans` is `ns` (default), `ew`, `all` (four agents, two teams, no robots), `none` (robots only: `new` plays the whole hand, and `show t.json` with no `--seat` shows it; `text-game --humans none --hands 20` does it without a file) or seats like `north,east`; seats not named are robots, and `--seat` must be one of the people. The last line of every output is `Status:` and `It is your move…`, `Waiting for …`, `You are dummy…` (your partner plays your cards, so you are done) or `The hand is over.` Only `act` when it is your move. Keep to your own seat: the table file holds every hand, and so does the seed, which only `new` and a finished hand print, so this is on trust. Keep tables outside the repository (say `/tmp/t.json`); `act` also leaves a `.lock` file beside it.

## Reading the output

- `Auction`: rows of four calls from the dealer, then a line for each call that has a meaning: what that call shows (the page's tooltip). With `--advice none` there are no such lines.
- `Advice:` (text; the page's HTML with `--advice html`): the robot's advice for your call. `Suggested:` is what it would bid, and it explains each bid by the points formula. With `--advice hover` there is instead `What each call would mean:`, a line for each legal call that has a meaning (its tooltip).
- `Legal calls:` and `Legal cards from N's hand:` are everything you may type, so never try a move to see whether it is legal.
- A hand is `S AK83 H J874 D - C 973` (spades first, `-` for none). In play you see your own hand and dummy's, which appears once the opening lead is made; the others show a count of cards.
- `Trick N: N QD, E 2D, S 4D, W AD; W won` lists a trick from its leader, and `This trick:` the cards played to the trick now.
- `Status:` ends every output; `Error:` is a refused move or a robot fault.

## Reproducing

When the hand is over, `Seed: N` names the seed: `--seed N` deals the same hands again. Quote the seed, the auction and the advice text when you report something.

## For experiments

`new` takes `--advice full|html|short|hover|none` (how much bidding advice the players see: `full` is all of it as text, `html` the page's snippet, `short` its summary and suggested bid, `hover` only what each call made and each legal call means, and `none` the bare auction) and `--player SEAT=LABEL` (say `south=haiku-high`, to record who plays), and `text-game result t.json` prints a finished hand as JSON: the contract, scores and whether the robots had the play model (for a hand in progress, only `"over": false` and whose move it is).

To compare players on fixed boards, see the `bridge-tournament` skill: `tournament setup` writes a prompt for each player, you start the players, and `tournament score` scores them in IMPs against the robots.
