# Models of a side's tricks that a person can read

`bid-data` plays many auctions of each deal with the big play model and records the declarer's
tricks.  `bid-features` turns those deals into two rows per played auction (see `TricksRow`), each
from one seat's point of view, with only what that seat could know: its own hand, and what the
table says the calls before the final contract bid show of the other three hands.

* perspective 0, **the bidder**: the seat that made the final contract bid.  It asks how many
  tricks its side will take.  It does not see the declarer's hand if its partner declares.
* perspective 1, **the defender**: the opponent to the bidder's left, who has heard the bid.
  It asks how many tricks its own side will take, so the chance that it sets a contract of level
  L is the chance of at least 8 - L tricks.

`tricks_model.py` fits for each perspective, for notrump and for suit contracts, an ordinal model

    P(tricks >= k) = sigmoid(a_k + s),   k = 1 ... 13,

where `s` is a sum of one table of numbers per feature and the `a_k` are 13 cutpoints.  A table
that must not decrease (more points, more trumps) is made of rises; the opponents' strength is
turned round so that more of it means fewer tricks.  Feature groups (`--groups`) are added to
`base`: the seat's points and trumps and the least and most that its partner's calls show.

* `who`: who opened (me, partner, an opponent, nobody), how many calls each of the pair has made,
  how many seats after the dealer the seat sits, and for the bidder whether it declares.
* `short`: short-suit points (3, 2, 1 for a void, singleton, doubleton outside the trump suit).
* `opp`: the least and most points that the opponents' calls show, the least cards in the trump
  suit, and the longest known fit that they have.

```bash
./target/release/bid-features --out rows.bin --every 8 run4-*.jsonl
python3 train-tricks/tricks_model.py rows.bin --groups who,short,opp --out DIR
```

Deals are split by seed, so a deal's auctions are never both in training and in test.

Test log loss (nats; lower is better), 800,000 training rows from the first five files of `run4`:

| model | none | base | +who | +opp | +who+short+opp |
|---|---|---|---|---|---|
| bidder, notrump | 2.347 | 2.156 | 2.067 | 2.114 | 2.058 |
| bidder, suit | 2.139 | 1.922 | 1.874 | 1.894 | 1.839 |
| defender, notrump | 2.347 | 2.211 | 2.066 | 2.108 | 2.054 |
| defender, suit | 2.137 | 1.933 | 1.866 | 1.880 | 1.838 |
