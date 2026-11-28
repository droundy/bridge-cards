#!/usr/bin/env python3
"""merge-guests.py MODELS GUESTS... > MERGED

Merges contest-referee --plays files of the same deals (same --seed and
--deals): MODELS from a run of the model entries, and GUESTS from runs in
which guests played against the host (--guests declare or defend, perhaps
long before).  Each guest's tables against the host are added to the
models' deals, so that contest-viewer.html and the matchpoints compare the
guests with every entry at the same tables.  The host must be an entry of
every run."""
import json, sys

models = [json.loads(l) for l in open(sys.argv[1])]
names = list(models[0]["entries"])
by_board = {d["board"]: d for d in models}
for path in sys.argv[2:]:
    for g in (json.loads(l) for l in open(path)):
        d = by_board.get(g["board"])
        if d is None:
            continue
        assert g["hands"] == d["hands"], f"board {g['board']} differs: not the same deals"
        gnames = g["entries"]
        for gi, gname in enumerate(gnames):
            if not gname.startswith("~"):
                continue
            if gname not in names:
                names.append(gname)
                for deal in models:
                    deal["entries"] = names
                    for row in deal["tables"]:
                        row.append(None)
                    deal["tables"].append([None] * len(names))
            ti = names.index(gname)
            for hi, hname in enumerate(gnames):
                if hname.startswith("~") or hname not in names:
                    continue
                h = names.index(hname)
                if g["tables"][gi][hi] is not None:
                    d["tables"][ti][h] = g["tables"][gi][hi]
                if g["tables"][hi][gi] is not None:
                    d["tables"][h][ti] = g["tables"][hi][gi]
for d in models:
    print(json.dumps(d))
