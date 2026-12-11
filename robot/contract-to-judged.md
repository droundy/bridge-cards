# Notes: replacing the contract rules with the judgement

These are findings, not documentation, a plan or a design. They are kept in the
repository so that later work can start from them; delete the file when that
work is done.

The question was where replacing the contract rules (`robot/src/ai/rules.rs`)
with the judgement (`robot/src/ai/compete.rs`, the `Judged` entries) would
hurt.

**Code compared:** commit 015e912 of the `judged-slams` branch (#93, stacked on
#86), on 11 December 2026. Neither PR was merged then, so check each claim
against the code as it is now. Only SAYC and 2/1 have a `Contract` entry
(`robot/src/ai/sayc.rs`). Sheets has none.

## How the two are combined now

- The `Contract` entry comes after the entries that describe a hand and before
  those that explore. The `Judged` entry comes near the end of the table.
- The robot takes the first entry before the judgement that fits, then the
  contract that the rules know, then the judgement (`ConventionalBid::choose`).
- The judgement weighs only the bids for which `Judged` is the default
  (`Convention::situation`). A bid that the rules give a meaning, or decide
  means nothing, is not its to make.

## What the judgement does not have

### Asking for aces and kings

- `add_judged_bids` leaves out 4NT and 5NT, so the judgement never weighs them.
- Without the rules the robot passes partner's Blackwood (1♠–4NT), Gerber
  (1NT–4♣) and quantitative 4NT (1NT–4NT).
- 4NT then has no meaning. 1NT–4♣ reads as six or more clubs and 1–7 points,
  and the 5♦ answer to Blackwood as six or more diamonds.
- The judgement scores each bid as the final contract, so a bid made to learn
  something has no value to it.
- The rules read the first step of an answer ("none or four") with the asker's
  own aces. From reading the code, the judgement would see only the hull of the
  two fits, "0 to 4 aces", which says nothing.

### Graded invitations

- The rules invite games in notrump and in a major that has been shown, and
  slams in notrump. Each invitation shows a range of points of its own (limit
  raise, 1NT–2NT, quantitative 4NT) and is answered by their "last chance" rule.
- The judgement invites only by raising partner's standing contract, only when
  it could have passed, when the contract is not doubled and when partner's bid
  was not itself judged (`compete/invites.rs`).
- Partner accepts by the same test whatever the level of the raise, so the level
  says nothing about strength.
- Without the rules, 1♥–3♥ reads as 5–14 points instead of a 10–11 limit raise.
- None of the 1,000 sampled hands bids 1NT–2NT, so it reads as any hand, and a
  hand that should invite passes.

### Exploring in a game force

- The rules bid the cheapest bid that is true, so skipping a bid denies it.
- Over a forcing bid the judgement weighs games and slams, with bids below game
  only as a last resort.
- It bids a suit only with six cards, or enough for eight with partner's fewest
  shown (`Situation::shortest`), so it cannot introduce a four-card suit.
- After 2♣–3♣ with `A3 AKQ975 AKT 97`, the rules bid 3♥ and the judgement 6♥.
- 2♣–2♦–2♠–3♠ reads as 0–1 points without the rules, since only the last resort
  makes it.

### Carrying on the conversation

- After partner's judged bid below game and a pass, the judgement weighs only
  passing and raising (`Kind::Respond`). Table entries may still describe other
  calls.
- That pass or raise shows nothing.

### Saying "I don't know yet"

The rules step aside when a better fit or a slam might still be found, and let
the exploring entries after them bid. The judgement nearly always has an
answer, so where it sits relative to those entries matters. With the `Contract`
entry deleted and nothing moved, exploring entries take hands that the rules
would have placed.

## Hidden dependencies

- **SAYC's single raise gets its maximum from the rules.** The raises marked
  `.limit()` in `sayc.rs` take their most points from where the rules' limit
  raise begins (`Convention::limit` and `ways_to_bid`, both in `rules.rs`).
  Without the rules, 1♠–2♠ silently goes from 6–9 dummy points to 6 or more, and
  some hands that should make a limit raise or force to game raise to two.
- **Booklet.** It would lose the invitation rows on the pages of responses and
  the written explanation of the contract rules. It would keep the judgement's
  explanation and the points sheet, but has no rows for what judged calls mean
  in particular auctions, which are found by dealing.
- **Advice.** "Possible contracts" uses `contract_needs` (25 points for 3NT, 33
  for a slam), which would then be a second yardstick that can disagree with the
  judgement's chances.
- **Shared helpers.** The judgement itself uses `rules::trump` and
  `Convention::game_forced_after`.

## Where they behave differently

- **13 tricks at notrump are overrated.** The contract rules hide this in SAYC
  and 2/1.
  - With 16 points opposite a 15–17 1NT, the judgement gives 7NT 46% and bids
    it. Sheets weighs it the same (47%), but a table entry bids 4NT first.
  - With 12 points opposite 2NT it also bids 7NT, at 55%.
  - Double dummy, over two balanced hands in the published 100,000 deals:

    | Points together | 12 or more tricks | 13 tricks |
    |---|---|---|
    | 31 | 66% | 13% |
    | 32 | 82% | 22% |
    | 33 | 94% | 34% |

  - The chance it gives 6NT (71%) is about right.
  - #93 already notes that the count reads 13 tricks hopefully.
- **What partner learns.** The rules show high-card, long or dummy points and
  aces, with a reason that a person can apply at the table. The judgement shows
  a range of high-card points and a length. Not all of this favours the rules:
  opposite a limit bid they show nothing, where the judgement reads 1NT–3NT as
  9–21 points.

Also noticed from reading the code, and not tested:

- A replay of the auction, as `EnsemblePlay` does, checks a judged call only by
  its bounds (`Hand::replayed`).
- What a judged bid shows comes from every sampled hand that the judgement would
  bid it with, including hands that an earlier table entry would take first.
- The judgement does not weigh after our side redoubles, where the contract
  rules still apply.

## Deleting the `Contract` entry

This is the entry added in `sayc.rs` just after `competition`, with its
`explain` call.

### Score

6,000 SAYC and 2/1 test deals of the published data, each side in turn bidding
without the entry against a side with it, scored double dummy as
`score_judged_entries` does.

- 903 of 12,000 auctions changed (7.5%).
- The side without the entry gained **+0.074 IMPs a deal** (standard error
  0.018), or +0.066 when contracts two or more down are doubled.
- Of its own final contracts in the changed auctions:

  | | Part-scores made | Games made | Small slams made | Grand slams made |
  |---|---|---|---|---|
  | With the entry | 166 of 211 | 516 of 609 | 59 of 66 | 3 of 3 |
  | Without | 100 of 118 | 335 of 454 | 160 of 247 | 36 of 68 |

By what the table with the rules made of the first call that differed:

| First difference | Auctions | IMPs to the side without |
|---|---|---|
| judged pass | 299 | +587 |
| rules invite | 190 | −83 |
| rules explore | 127 | +135 |
| table entry | 82 | −11 |
| rules place a game in a game force | 53 | +2 |
| rules last chance | 50 | +81 |
| rules sure | 48 | +76 |
| judged bid | 41 | +76 |
| ace or king ask | 12 | +13 |
| no meaning | 1 | +12 |

Most of the gain is where the judgement had passed and now bids, mostly 4♥, 4♠
and small slams. The likely reason is that it may not use a bid that the rules
have claimed, so the gain does not show that it does the rules' job better.
Double dummy also says nothing about how well a human partner could follow.

### Tests

25 of 244 `robot` library tests failed. `sayc_has_no_holes` passed.

- Asking: `sayc_asks_for_aces_and_kings_as_the_booklet_says`,
  `sayc_answers_a_doubled_ask_for_aces`,
  `sayc_blackwood_asks_only_when_it_can_stop`,
  `sayc_slam_asks_need_the_cards_to_ask_with`
- Invitations and raises: `sayc_invites_a_notrump_slam_only_with_4nt`,
  `the_rules_invite_only_in_a_suit_that_was_shown`,
  `sayc_raises_a_major_as_the_booklet_says`,
  `sayc_jumps_to_three_and_four_of_a_major_as_the_booklet_says`,
  `test_two_over_one_forcing_notrump_and_limit_raise`,
  `points_are_shown_in_their_own_count`
- Exploring and forcing: `sayc_game_force_explores_before_an_unsupported_game`,
  `sayc_jump_shifts_and_explores_in_a_game_force`,
  `it_does_not_pass_a_forcing_bid`
- Responses: `sayc_responds_as_the_booklet_says`,
  `sayc_responds_to_1nt_as_the_booklet_says`,
  `sayc_responds_to_3nt_as_the_booklet_says`, `test_sayc_responses`
- Advice and booklet: `advice_after_a_one_spade_opening`,
  `advice_after_one_notrump`, `advice_names_four_of_a_major_as_the_game`,
  `advice_on_a_rebid_after_one_notrump`, `a_table_explains_how_it_bids`,
  `suits_are_written_as_letters`
- Others: `daily_column_puzzles`, and `the_two_sides_see_opposite_results`,
  which also fails now and then without the play model

### Speed

Native, 400 SAYC deals: 52 ms of bidding a deal with the entry and 49 ms
without. The slowest single call went from 89 ms to 193 ms. Not tried in a
browser.
