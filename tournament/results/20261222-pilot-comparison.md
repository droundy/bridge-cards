# Comparison on 2 deals (4 tables) that every run finished

**The runs saw different advice** (haiku: none, haiku: full, sonnet-low: none, sonnet-low: full), so a difference may be the advice's.

| seed | board | side | haiku | haiku | sonnet-low | sonnet-low |
|---|---|---|---|---|---|---|
| 285321507 | b001 | ew | +0 | +0 | +4 | +0 |
| 285321507 | b001 | ns | +2 | -6 | -6 | -5 |
| 4047254039 | b002 | ew | +6 | +0 | -1 | -1 |
| 4047254039 | b002 | ns | -10 | -6 | -8 | -6 |

Team IMPs against the robots per deal (NS + EW; standard error):

- haiku: -1.00 (3.00)
- haiku: -6.00 (0.00)
- sonnet-low: -5.50 (3.50)
- sonnet-low: -6.00 (1.00)

Difference of each pair on the same deals, after summing NS and EW:

- haiku minus haiku: +5.00 IMPs a deal (standard error 3.00), no clear difference
- haiku minus sonnet-low: +4.50 IMPs a deal (standard error 0.50), first is better
- haiku minus sonnet-low: +5.00 IMPs a deal (standard error 2.00), first is better
- haiku minus sonnet-low: -0.50 IMPs a deal (standard error 3.50), no clear difference
- haiku minus sonnet-low: +0.00 IMPs a deal (standard error 1.00), no clear difference
- sonnet-low minus sonnet-low: +0.50 IMPs a deal (standard error 2.50), no clear difference
