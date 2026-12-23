# Comparison on 8 deals (16 tables) that every run finished

| seed | board | side | haiku-none | sonnet-low-none | sonnet-high-none | opus-medium-none |
|---|---|---|---|---|---|---|
| 285321507 | b001 | ew | -2 | -4 | -2 | +0 |
| 285321507 | b001 | ns | -8 | -6 | -4 | -11 |
| 312228437 | b008 | ew | -2 | +0 | +0 | +0 |
| 312228437 | b008 | ns | -13 | -15 | -11 | -11 |
| 835680252 | b003 | ew | -10 | +0 | +0 | +0 |
| 835680252 | b003 | ns | +6 | +5 | +0 | +5 |
| 1175630218 | b007 | ew | -7 | -7 | -7 | -5 |
| 1175630218 | b007 | ns | -5 | +0 | +0 | +5 |
| 2194980509 | b006 | ew | +0 | -6 | +0 | +0 |
| 2194980509 | b006 | ns | -14 | +1 | +0 | +8 |
| 2645009509 | b005 | ew | +1 | +1 | +0 | +0 |
| 2645009509 | b005 | ns | -3 | -3 | -2 | -1 |
| 3305660685 | b004 | ew | -13 | +13 | -13 | -1 |
| 3305660685 | b004 | ns | +0 | +0 | +0 | +0 |
| 4047254039 | b002 | ew | -1 | +0 | -1 | +0 |
| 4047254039 | b002 | ns | -8 | -10 | +0 | -8 |

Team IMPs against the robots per deal (NS + EW; standard error):

- haiku-none: -9.88 (1.66)
- sonnet-low-none: -3.88 (3.21)
- sonnet-high-none: -5.00 (1.79)
- opus-medium-none: -2.38 (2.51)

Difference of each pair on the same deals, after summing NS and EW:

- haiku-none minus sonnet-low-none: -6.00 IMPs a deal (standard error 3.21), no clear difference
- haiku-none minus sonnet-high-none: -4.88 IMPs a deal (standard error 1.60), second is better
- haiku-none minus opus-medium-none: -7.50 IMPs a deal (standard error 2.75), second is better
- sonnet-low-none minus sonnet-high-none: +1.12 IMPs a deal (standard error 3.85), no clear difference
- sonnet-low-none minus opus-medium-none: -1.50 IMPs a deal (standard error 2.73), no clear difference
- sonnet-high-none minus opus-medium-none: -2.62 IMPs a deal (standard error 2.32), no clear difference

---

Team IMPs against the robots per deal (NS + EW; standard error):

- haiku-none: -9.88 (1.66)
- haiku-full: -6.38 (2.04)

Difference of each pair on the same deals, after summing NS and EW:

- haiku-none minus haiku-full: -3.50 IMPs a deal (standard error 2.02), no clear difference

Team IMPs against the robots per deal (NS + EW; standard error):

- sonnet-low-none: -3.88 (3.21)
- sonnet-low-full: -5.38 (2.08)

Difference of each pair on the same deals, after summing NS and EW:

- sonnet-low-none minus sonnet-low-full: +1.50 IMPs a deal (standard error 2.25), no clear difference

Team IMPs against the robots per deal (NS + EW; standard error):

- opus-medium-none: -2.38 (2.51)
- opus-medium-full: -1.75 (2.27)

Difference of each pair on the same deals, after summing NS and EW:

- opus-medium-none minus opus-medium-full: -0.62 IMPs a deal (standard error 2.52), no clear difference

