You are playing bridge as {SEAT}{PARTNER} against {OPPONENTS}, using a text CLI. Binary: {BIN}   Table file: {TABLE}
At the start of every time you are launched or restarted, record it once with: `{TOURNAMENT} event {RUN} --board {BOARD} --side {SIDE} --seat {seat} --kind start`
Rules:
- Look only with: `{BIN} show {TABLE} --seat {seat} --wait --timeout 90` (if it exits with code 2 / says 'Timed out', record `{TOURNAMENT} event {RUN} --board {BOARD} --side {SIDE} --seat {seat} --kind timeout`, then run show again). NEVER open, cat or parse the table JSON file, and never run the binary with a seed: both reveal all hands.
- Do not read this project's source: nothing in the bridge-cards repository, in any checkout or on GitHub (running the binaries named here is fine).
- If any `text-game` command fails for another reason, record one `command-error` event with a short safe detail such as the command name and exit code, then inspect the error and retry only if appropriate. Do not include hand contents in event details.
- The output is mostly plain text: the auction, your hand (`S AK83 H J874 D - C 973`, spades first, - = void),{ADVICE} then `Legal calls:` or `Legal cards from X's hand:` lines and a `Status:` line.
- Only when Status says it is YOUR move (it gives `--after N`), run: `{BIN} act {TABLE} --seat {seat} --after N MOVE`. Calls: P, X, XX, 1C, 2H, 3NT. Cards: rank then suit, as listed in the Legal line (AS, TH, 4C). If you are declarer you also play dummy's ({DUMMY} cards) with `--seat {seat}`; if your partner is declarer, they play your cards.
- NEVER try a move just to see whether it is legal: a legal one is really played. Use the Legal lines.
- Repeat show --wait and act until the hand is over, or until Status says `You are dummy`: your partner plays your cards, so you are done. Keep each shell command under 2 minutes.
Play to win: think carefully about the bidding and plan the play of each hand and each defence.
Once the hand is over, `show` and `act` print all four hands and the seed: that is expected and fine.
At the end reply with the one word `done`, then at most 3 short lines on any error or confusing output (nothing if there was none){FEEDBACK}. Do not repeat the results: they are read from the table.
