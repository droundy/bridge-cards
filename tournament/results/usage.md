# Cost of the runs

One line for each run: label, boards, advice, sessions, tokens and tool calls (from the Agent tool's report of each subagent: its context, so cached reads are counted), and the laptop's Claude Pro meters (5-hour / weekly) around the group of runs. Players are subagents started by the laptop session; commit 5d49563.

| run | boards | advice | sessions | subagent tokens | tool calls | notes |
|---|---|---|---|---|---|---|
| 20261222-haiku-none | 2 | none | 8 | 724k | 238 | |
| 20261222-haiku-full | 2 | full | 8 | 696k | 204 | |
| 20261222-sonnet-low-none | 2 | none | 8 | 590k | 141 | Sonnet, low effort |
| 20261222-sonnet-low-full | 2 | full | 9 | 664k | 142 | one West player stopped one card early and was restarted |

A session is 60k tokens at the least (a player who is dummy or whose side passes out: 4 to 9 tool calls) and 125k at the most, 80k on average for a player who plays a hand, 30 or so tool calls. Almost all of it is the instructions and tools that the subagent starts with, and the history that it reads again with every call.

The four runs together moved the laptop's Claude Pro meters from 39% to 55% of the 5-hour allowance and from 32% to 34% of the weekly one (the rest of that session's own work is in the same figures, and they are whole percents). So the 5-hour allowance, not the weekly one, limits how fast runs can go: about one 2-board run for each 4 points of it.
