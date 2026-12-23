# Comparison on 8 deals (16 tables) that every run finished

**The runs saw different advice** (haiku-full: full, haiku-none: none, opus-medium-full: full, opus-medium-none: none, sonnet-high-none: none, sonnet-low-full: full, sonnet-low-none: none), so a difference may be the advice's.

| seed | board | side | haiku-full | haiku-none | opus-medium-full | opus-medium-none | sonnet-high-none | sonnet-low-full | sonnet-low-none |
|---|---|---|---|---|---|---|---|---|---|
| 285321507 | b001 | ew | -2 | -2 | +5 | +0 | -2 | -3 | -4 |
| 285321507 | b001 | ns | -6 | -8 | -11 | -11 | -4 | -6 | -6 |
| 312228437 | b008 | ew | -2 | -2 | +0 | +0 | +0 | -2 | +0 |
| 312228437 | b008 | ns | -15 | -13 | +0 | -11 | -11 | -15 | -15 |
| 835680252 | b003 | ew | -10 | -10 | +0 | +0 | +0 | +0 | +0 |
| 835680252 | b003 | ns | +0 | +6 | +5 | +5 | +0 | -2 | +5 |
| 1175630218 | b007 | ew | -5 | -7 | -5 | -5 | -7 | -5 | -7 |
| 1175630218 | b007 | ns | -3 | -5 | -3 | +5 | +0 | +5 | +0 |
| 2194980509 | b006 | ew | -6 | +0 | +0 | +0 | +0 | -2 | -6 |
| 2194980509 | b006 | ns | +0 | -14 | +8 | +8 | +0 | -2 | +1 |
| 2645009509 | b005 | ew | +2 | +1 | -11 | +0 | +0 | +1 | +1 |
| 2645009509 | b005 | ns | -1 | -3 | +0 | -1 | -2 | -2 | -3 |
| 3305660685 | b004 | ew | -1 | -13 | -1 | -1 | -13 | -1 | +13 |
| 3305660685 | b004 | ns | +0 | +0 | +0 | +0 | +0 | +0 | +0 |
| 4047254039 | b002 | ew | +6 | -1 | +0 | +0 | -1 | -1 | +0 |
| 4047254039 | b002 | ns | -8 | -8 | -1 | -8 | +0 | -8 | -10 |

Team IMPs against the robots per deal (NS + EW; standard error):

- haiku-full: -6.38 (2.04)
- haiku-none: -9.88 (1.66)
- opus-medium-full: -1.75 (2.27)
- opus-medium-none: -2.38 (2.51)
- sonnet-high-none: -5.00 (1.79)
- sonnet-low-full: -5.38 (2.08)
- sonnet-low-none: -3.88 (3.21)

Matchpoints among these runs and the robots, as if they had all played the boards at one club: at each table, the share of the other entries that scored less, with half for the same score (standard error across deals). They depend on who is compared.

- robots: 70.5% (4.99)
- opus-medium-full: 63.4% (5.08)
- opus-medium-none: 61.6% (5.72)
- sonnet-high-none: 47.8% (4.91)
- sonnet-low-none: 44.2% (5.56)
- haiku-full: 42.4% (8.68)
- sonnet-low-full: 38.4% (7.07)
- haiku-none: 31.7% (5.07)

Difference of each pair on the same deals, after summing NS and EW:

- haiku-full minus haiku-none: +3.50 IMPs a deal (standard error 2.02), no clear difference
- haiku-full minus opus-medium-full: -4.62 IMPs a deal (standard error 3.50), no clear difference
- haiku-full minus opus-medium-none: -4.00 IMPs a deal (standard error 2.81), no clear difference
- haiku-full minus sonnet-high-none: -1.38 IMPs a deal (standard error 2.38), no clear difference
- haiku-full minus sonnet-low-full: -1.00 IMPs a deal (standard error 1.78), no clear difference
- haiku-full minus sonnet-low-none: -2.50 IMPs a deal (standard error 2.85), no clear difference
- haiku-none minus opus-medium-full: -8.12 IMPs a deal (standard error 3.23), second is better
- haiku-none minus opus-medium-none: -7.50 IMPs a deal (standard error 2.75), second is better
- haiku-none minus sonnet-high-none: -4.88 IMPs a deal (standard error 1.60), second is better
- haiku-none minus sonnet-low-full: -4.50 IMPs a deal (standard error 2.05), second is better
- haiku-none minus sonnet-low-none: -6.00 IMPs a deal (standard error 3.21), no clear difference
- opus-medium-full minus opus-medium-none: +0.62 IMPs a deal (standard error 2.52), no clear difference
- opus-medium-full minus sonnet-high-none: +3.25 IMPs a deal (standard error 2.51), no clear difference
- opus-medium-full minus sonnet-low-full: +3.62 IMPs a deal (standard error 3.31), no clear difference
- opus-medium-full minus sonnet-low-none: +2.12 IMPs a deal (standard error 3.62), no clear difference
- opus-medium-none minus sonnet-high-none: +2.62 IMPs a deal (standard error 2.32), no clear difference
- opus-medium-none minus sonnet-low-full: +3.00 IMPs a deal (standard error 1.70), no clear difference
- opus-medium-none minus sonnet-low-none: +1.50 IMPs a deal (standard error 2.73), no clear difference
- sonnet-high-none minus sonnet-low-full: +0.38 IMPs a deal (standard error 2.40), no clear difference
- sonnet-high-none minus sonnet-low-none: -1.12 IMPs a deal (standard error 3.85), no clear difference
- sonnet-low-full minus sonnet-low-none: -1.50 IMPs a deal (standard error 2.25), no clear difference
