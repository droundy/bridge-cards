#!/usr/bin/env python3
"""Compares a model's predicted chance that a contract makes with how often it made.

usage: check_contract.py MODELS.npy ROWS.bin STRAIN LEVEL

Only rows of auction 0 (the table's own auction) in that contract are used.
"""
import sys
import numpy as np
sys.path.insert(0, __file__.rsplit('/', 1)[0])
import tricks_model as tm

models = np.load(sys.argv[1], allow_pickle=True).item()
d = tm.load(sys.argv[2])
strain, level = int(sys.argv[3]), int(sys.argv[4])
kind = 'notrump' if strain == 4 else 'suit'
for perspective, who in [(0, 'bidder'), (1, 'defender')]:
    rows = np.where((d['auction'] == 0) & (d['strain'] == strain) & (d['level'] == level) & (d['dbl'] == 0)
                    & (d['perspective'] == perspective))[0]
    model = models[f'{who} {kind}']
    X, _ = tm.design(d, rows, [tuple(f) for f in model['features']])
    P = tm.predict_ordinal(model['ordinal'], X)
    y = d['tricks'][rows]
    need = 6 + level if perspective == 0 else 8 - level
    pred = P[:, need:].sum(1)
    act = (y >= need).astype(float)
    base = np.bincount(y, minlength=14) / len(y)
    print(f'== {who}: {len(rows)} deals; {"makes" if perspective == 0 else "is set"} with {need}+ tricks')
    print(f'   predicted {pred.mean():.4f}   actual {act.mean():.4f}')
    print(f'   mean tricks predicted {P @ np.arange(14) @ np.ones(len(rows)) / len(rows):.3f}   actual {y.mean():.3f}')
    print(f'   log loss of the trick count: model {tm.logloss(P, y):.4f}   this contract\'s own frequencies {tm.logloss(np.tile(base, (len(y), 1)), y):.4f}')
    print('   by predicted chance:  bin          deals   predicted   actual')
    edges = [0, .1, .2, .3, .4, .5, .6, .7, .8, .9, 1.0001]
    for lo, hi in zip(edges[:-1], edges[1:]):
        s = (pred >= lo) & (pred < hi)
        if s.sum():
            print(f'                         {lo:.1f}-{min(hi, 1):.1f}   {s.sum():8d}   {pred[s].mean():8.3f}   {act[s].mean():8.3f}')
    print('   tricks:  ' + ' '.join(f'{k:6d}' for k in range(14)))
    print('   actual   ' + ' '.join(f'{base[k]:6.3f}' for k in range(14)))
    print('   model    ' + ' '.join(f'{v:6.3f}' for v in P.mean(0)))
    print()
