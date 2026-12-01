#!/usr/bin/env python3
"""Prints the distribution of tricks that a saved model gives for a few hands and auctions.

usage: examples.py tricks_models_base+who+short+opp.npy
"""
import sys
import numpy as np
from scipy.special import expit

m = np.load(sys.argv[1], allow_pickle=True).item()

def distribution(name, **x):
    """P(tricks = 0..13) for the model `name` ('bidder notrump', 'defender suit', ...)."""
    mod = m[name]
    x = dict(x)
    x['oppmin_inv'] = 40 - min(x['oppmin'], 40)
    x['oppmax_inv'] = 40 - min(x['oppmax'], 40)
    x['opptrump_inv'] = 13 - min(x['opptrump'], 13)
    x['oppfit_inv'] = 13 - min(x['oppfit'], 13)
    s = 0.0
    off = 0
    for _, col, size, _ in mod['features']:
        s += mod['ordinal']['w'][off + min(x[col], size - 1)]
        off += size
    G = np.concatenate([[1.0], expit(mod['ordinal']['a'] + s), [0.0]])
    return G[:14] - G[1:]

def show(title, name, level, **x):
    p = distribution(name, **x)
    ge = lambda k: p[k:].sum()
    need = 6 + level if name.startswith('bidder') else 8 - level
    print(f'{title}')
    print('   tricks    ' + ' '.join(f'{k:5d}' for k in range(0, 14)))
    print('   P(=)      ' + ' '.join(f'{p[k]:5.2f}' for k in range(0, 14)))
    what = 'makes' if name.startswith('bidder') else 'is set'
    print(f'   mean {np.dot(np.arange(14), p):.1f} tricks;  P({need}+ tricks) = {ge(need):.2f}  (contract {what})\n')

nt = dict(strain=4, pLmin=0, pLmax=13, opptrump=0)
quiet = dict(oppmin=0, oppmax=40, oppfit=0)
if __name__ == '__main__':
    print('=== BIDDER (the seat that makes the final bid), its side takes the tricks ===\n')
    for hcp, short in [(8, 1), (11, 1), (14, 1)]:
        show(f'3NT: partner opened 1NT (15-17), I hold {hcp} points, balanced; partner declares',
             'bidder notrump', 3, **nt, **quiet, hcp=hcp, len=4, phmin=15, phmax=17, opener=1, my_calls=0,
             partner_calls=1, position=2, declares=0, short=short, pshmin=0, pshmax=3)
    suit = dict(strain=2, pLmin=3, pLmax=13, opptrump=0)
    show('4H: I opened 1H with 14 points, 6 hearts, a singleton; partner raised showing 6-9 points and 3+ hearts',
         'bidder suit', 4, **suit, **quiet, hcp=14, len=6, phmin=6, phmax=9, opener=0, my_calls=1, partner_calls=1,
         position=0, declares=1, short=3, pshmin=0, pshmax=6)
    show('   same, but the opponents overcalled 1S (8+ points, 5+ spades)',
         'bidder suit', 4, **suit, hcp=14, len=6, phmin=6, phmax=9, opener=0, my_calls=1, partner_calls=1,
         position=0, declares=1, short=3, pshmin=0, pshmax=6, oppmin=8, oppmax=40, oppfit=5)
    show('   same, but I hold only 11 points',
         'bidder suit', 4, **suit, **quiet, hcp=11, len=6, phmin=6, phmax=9, opener=0, my_calls=1, partner_calls=1,
         position=0, declares=1, short=3, pshmin=0, pshmax=6)
    show('2S: opponents opened 1H, I overcalled 1S with 12 points and 5 spades, partner raised showing 6-9; I bid 2S',
         'bidder suit', 2, strain=3, pLmin=3, pLmax=13, opptrump=0, hcp=12, len=5, phmin=6, phmax=9, opener=2,
         my_calls=1, partner_calls=1, position=1, declares=1, short=2, pshmin=0, pshmax=6, oppmin=12, oppmax=40, oppfit=5)

    print('=== DEFENDER (the opponent to the bidder\'s left), the defenders take the tricks ===\n')
    for hcp, L in [(5, 2), (9, 3), (14, 4)]:
        show(f'4S: opponents opened and bid 4S (showing 15-18 points, 5+ spades); I hold {hcp} points and {L} spades; partner has shown nothing',
             'defender suit', 4, strain=3, pLmin=0, pLmax=13, hcp=hcp, len=L, phmin=0, phmax=40, opener=2,
             my_calls=1, partner_calls=0, position=1, short=2, pshmin=0, pshmax=9, oppmin=15, oppmax=40,
             opptrump=5, oppfit=5)
    for hcp in (6, 10, 14):
        show(f'3NT: opponents opened 1NT (15-17), bid 3NT after; I hold {hcp} points and a 5-card suit; partner has shown nothing',
             'defender notrump', 3, hcp=hcp, len=5, phmin=0, phmax=40, opener=2, my_calls=1, partner_calls=0,
             position=1, short=1, pshmin=0, pshmax=12, oppmin=25, oppmax=31, oppfit=0, opptrump=0)
