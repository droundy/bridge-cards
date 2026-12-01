#!/usr/bin/env python3
"""Fits models that predict the declarer's tricks from the declarer's hand and what dummy's calls show.

usage: tricks_model.py ROWS.bin [--train N] [--test N] [--lam L] [--out DIR]

ROWS.bin is what `bid-features` writes (32 bytes a row, see `TricksRow`).  For
notrump contracts and for suit contracts it fits

  * the unconditional distribution of tricks (the baseline),
  * an ordinal model that a person can read: P(tricks >= k) = sigmoid(a_k + s),
    where s is the sum of one table of numbers for each feature (the declarer's
    points, the declarer's length in the trump suit, the least and most that
    dummy has shown in points and in trumps), and a_k are 13 cutpoints, and
  * a richer reference: the same tables with a separate table for each
    number of tricks (a softmax over the 14 outcomes),

and prints their log loss on deals that were not used to fit them.
"""
import sys, json, argparse
import numpy as np
import scipy.sparse as sp
from scipy.optimize import minimize
from scipy.special import expit, logsumexp

COLS = ['perspective', 'strain', 'tricks', 'hcp', 'lhcp', 'shcp', 'len', 'phmin', 'phmax', 'plmin', 'plmax',
        'psmin', 'psmax', 'pLmin', 'pLmax', 'level', 'dbl', 'opener', 'my_calls', 'partner_calls', 'position',
        'declares', 'short', 'pshmin', 'pshmax', 'oppmin', 'oppmax', 'opptrump', 'oppfit']

def load(path):
    a = np.fromfile(path, dtype=np.uint8).reshape(-1, 36)
    d = {n: a[:, i].astype(np.int64) for i, n in enumerate(COLS)}
    word = a[:, 32:36].copy().view('<u4')[:, 0]
    d['seed'] = (word & 0xffffff).astype(np.int64)
    d['auction'] = (word >> 24).astype(np.int64)
    # What the pair has between them, as far as dummy's calls show: the least
    # and the most.  A most that the calls do not bound is its own bin.
    d['tpmin'] = np.minimum(d['hcp'] + d['phmin'], 44)
    d['tpmax'] = np.where(d['phmax'] < 37, np.minimum(d['hcp'] + d['phmax'], 44), 45)
    d['lmin'] = np.minimum(d['len'] + d['pLmin'], 16)
    d['lmax'] = np.where(d['pLmax'] < 13, np.minimum(d['len'] + d['pLmax'], 16), 17)
    # The opponents' strength and length, turned round so that more of them means a larger number
    # for fewer tricks, which is what a table that never decreases wants.
    d['oppmin_inv'] = 40 - np.minimum(d['oppmin'], 40)
    d['oppmax_inv'] = 40 - np.minimum(d['oppmax'], 40)
    d['opptrump_inv'] = 13 - np.minimum(d['opptrump'], 13)
    d['oppfit_inv'] = 13 - np.minimum(d['oppfit'], 13)
    return d

# Each feature is a table indexed by an integer in 0..size-1: (label, column, size, mono).  The
# first `mono` entries of a table never decrease (more points or more trumps never mean fewer
# tricks); any others are free.
# Features come in groups.  `base` is the seat's own points and trumps and the least and most that
# partner's calls show; `who` is which hand is which (who opened, how many calls each of the pair has
# made, where the seat sits, and, for the bidder, whether it declares); `short` is short-suit points;
# `opp` is what the opponents' calls show, turned round (see `load`) so that a larger number is
# fewer of them.  `--groups` adds the others to `base`.
def group(name, kind, perspective):
    notrump = kind == 'notrump'
    if name == 'base':
        f = [('own points', 'hcp', 38, 38), ('own longest suit' if notrump else 'own trumps', 'len', 14, 0 if notrump else 14),
             ('partner points, least', 'phmin', 38, 38), ('partner points, most', 'phmax', 38, 38)]
        if not notrump:
            f += [('partner trumps, least', 'pLmin', 14, 14), ('partner trumps, most', 'pLmax', 14, 14),
                  ('suit (C D H S)', 'strain', 4, 0)]
        return f
    if name == 'who':
        f = [('opener (me, partner, opponent, nobody)', 'opener', 4, 0), ('my calls (0, 1, 2, 3+)', 'my_calls', 4, 0),
             ('partner calls (0, 1, 2, 3+)', 'partner_calls', 4, 0), ('seats after the dealer', 'position', 4, 0)]
        if perspective == 0:
            f.append(('I am the declarer', 'declares', 2, 0))
        return f
    if name == 'short':
        return [('own short-suit points', 'short', 10, 10), ('partner short-suit points, least', 'pshmin', 10, 10),
                ('partner short-suit points, most', 'pshmax', 10, 10)]
    if name == 'opp':
        f = [('opponents show points, least (fewer is better)', 'oppmin_inv', 41, 41),
             ('opponents show points, most (fewer is better)', 'oppmax_inv', 41, 41)]
        if not notrump:
            f.append(('opponents show trumps, least (fewer is better)', 'opptrump_inv', 14, 14))
        f.append(('opponents show a fit, least (fewer is better)', 'oppfit_inv', 14, 14))
        return f
    raise ValueError(name)

def design(d, rows, features):
    cols, offsets, o = [], [], 0
    for _, name, size, _ in features:
        cols.append(np.minimum(d[name][rows], size - 1) + o)
        offsets.append(o)
        o += size
    n = len(rows)
    X = sp.csr_matrix((np.ones(n * len(cols)), np.concatenate([c[:, None] for c in cols], 1).ravel(),
                       np.arange(0, n * len(cols) + 1, len(cols))), shape=(n, o))
    return X, offsets

def smooth_penalty(w, features, lam):
    """lam times the squared second differences of each table, and its gradient."""
    total, grad, o = 0.0, np.zeros_like(w), 0
    for _, _, size, mono in features:
        n = mono if mono else size
        t = w[o:o + n]
        dd = t[2:] - 2 * t[1:-1] + t[:-2]
        total += lam * np.sum(dd ** 2)
        g = np.zeros(n)
        g[2:] += 2 * lam * dd; g[1:-1] -= 4 * lam * dd; g[:-2] += 2 * lam * dd
        grad[o:o + n] = g
        o += size
    return total, grad

def tables(u, features):
    """The weights from the free numbers u: each table's mono part starts at u[0] and rises by
    softplus of the next numbers, so it never decreases."""
    w, o = np.zeros_like(u), 0
    for _, _, size, mono in features:
        if mono:
            w[o] = u[o]
            w[o + 1:o + mono] = u[o] + np.cumsum(np.logaddexp(0, u[o + 1:o + mono]))
        w[o + mono:o + size] = u[o + mono:o + size]
        o += size
    return w

def tables_backprop(u, gw, features):
    """The gradient with respect to u, given the gradient gw with respect to the weights."""
    gu, o = np.zeros_like(u), 0
    for _, _, size, mono in features:
        if mono:
            gu[o] = gw[o:o + mono].sum()
            tail = np.cumsum(gw[o + 1:o + mono][::-1])[::-1]       # sum of gw[i] for i >= j
            gu[o + 1:o + mono] = expit(u[o + 1:o + mono]) * tail
        gu[o + mono:o + size] = gw[o + mono:o + size]
        o += size
    return gu

def fit_ordinal(X, y, features, lam):
    """P(T >= k) = sigmoid(a_k + X w), k = 1..13; a decreases with k."""
    n, m = X.shape
    def unpack(p):
        w = tables(p[:m], features); a1 = p[m]; d = p[m + 1:]
        a = a1 - np.concatenate([[0.0], np.cumsum(np.exp(d))])  # a_1..a_13
        return w, a1, d, a
    def probs(s, a):
        G = expit(a[None, :] + s[:, None])            # P(T >= k), k = 1..13
        G = np.concatenate([np.ones((len(s), 1)), G, np.zeros((len(s), 1))], 1)  # k = 0..14
        return G
    def f(p):
        w, a1, d, a = unpack(p)
        s = X @ w
        G = probs(s, a)
        idx = np.arange(n)
        pt = np.maximum(G[idx, y] - G[idx, y + 1], 1e-12)
        loss = -np.mean(np.log(pt))
        g = G * (1 - G)                               # dG/d(a_k + s)
        dLda = np.zeros((n, 15))                      # w.r.t. a_k for k = 0..14 (0 and 14 are constants)
        dLda[idx, y] += -g[idx, y] / pt
        dLda[idx, y + 1] += g[idx, y + 1] / pt
        dLds = dLda.sum(1)
        gw = X.T @ dLds / n
        dla = dLda[:, 1:14].sum(0) / n               # per cutpoint a_1..a_13
        ga1 = dla.sum()
        # a_k = a1 - sum_{j<k} exp(d_j)  (j = 0..11 for k = 2..13)
        gd = np.array([-np.exp(d[j]) * dla[j + 1:].sum() for j in range(12)])
        pen, pg = smooth_penalty(w, features, lam)
        ridge = 1e-6
        loss += pen + ridge * np.sum(w ** 2)
        gw = gw + pg + 2 * ridge * w
        return loss, np.concatenate([tables_backprop(p[:m], gw, features), [ga1], gd])
    u0 = np.zeros(m)
    o = 0
    for _, _, size, mono in features:
        u0[o + 1:o + mono] = -3.0
        o += size
    p0 = np.concatenate([u0, [3.0], np.log(np.full(12, 0.5))])
    r = minimize(f, p0, jac=True, method='L-BFGS-B', options={'maxiter': 400, 'maxfun': 600})
    w, a1, d, a = unpack(r.x)
    return {'w': w, 'a': a, 'loss': r.fun, 'iters': r.nit}

def predict_ordinal(model, X):
    s = X @ model['w']
    G = expit(model['a'][None, :] + s[:, None])
    G = np.concatenate([np.ones((len(s), 1)), G, np.zeros((len(s), 1))], 1)
    return np.maximum(G[:, :14] - G[:, 1:], 1e-12)

def fit_softmax(X, y, features, lam):
    n, m = X.shape
    Y = sp.csr_matrix((np.ones(n), (np.arange(n), y)), shape=(n, 14))
    def f(p):
        W = p[:m * 14].reshape(m, 14); b = p[m * 14:]
        z = X @ W + b
        lse = logsumexp(z, axis=1)
        P = np.exp(z - lse[:, None])
        loss = -np.mean(z[np.arange(n), y] - lse)
        D = (P - Y.toarray()) / n if n < 0 else (P - np.asarray(Y.todense())) / n
        gW = X.T @ D; gb = D.sum(0)
        pen = 0.0
        for c in range(14):
            pc, gc = smooth_penalty(W[:, c], features, lam)
            pen += pc; gW[:, c] += gc
        ridge = 1e-6
        loss += pen + ridge * np.sum(W ** 2)
        gW += 2 * ridge * W
        return loss, np.concatenate([gW.ravel(), gb])
    r = minimize(f, np.zeros(m * 14 + 14), jac=True, method='L-BFGS-B', options={'maxiter': 300, 'maxfun': 400})
    return {'W': r.x[:m * 14].reshape(m, 14), 'b': r.x[m * 14:], 'loss': r.fun, 'iters': r.nit}

def predict_softmax(model, X):
    z = X @ model['W'] + model['b']
    return np.exp(z - logsumexp(z, axis=1)[:, None])

def logloss(P, y):
    return -np.mean(np.log(np.maximum(P[np.arange(len(y)), y], 1e-12)))

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('rows'); ap.add_argument('--train', type=int, default=1_500_000)
    ap.add_argument('--test', type=int, default=1_000_000); ap.add_argument('--lam', type=float, default=1e-3)
    ap.add_argument('--out', default='.'); ap.add_argument('--reference', action='store_true')
    ap.add_argument('--groups', default='', help='comma separated: who, short, opp')
    ap.add_argument('--perspective', default='0,1', help='0 the bidder, 1 the opponent to its left')
    args = ap.parse_args()
    groups = ['base'] + [g for g in args.groups.split(',') if g]
    d = load(args.rows)
    test_rows = np.where(d['seed'] % 5 == 0)[0]; train_rows = np.where(d['seed'] % 5 != 0)[0]
    rng = np.random.default_rng(0)
    out = {}
    for perspective in [int(p) for p in args.perspective.split(',')]:
        for kind, sel in [('notrump', d['strain'] == 4), ('suit', d['strain'] < 4)]:
            sel = sel & (d['perspective'] == perspective)
            name = f'{"bidder" if perspective == 0 else "defender"} {kind}'
            features = [f for g in groups for f in group(g, kind, perspective)]
            tr = rng.permutation(train_rows[sel[train_rows]])[:args.train]
            te = rng.permutation(test_rows[sel[test_rows]])[:args.test]
            Xtr, _ = design(d, tr, features); Xte, _ = design(d, te, features)
            ytr, yte = d['tricks'][tr], d['tricks'][te]
            base = np.bincount(ytr, minlength=14) / len(ytr)
            print(f'== {name} ({"+".join(groups)}): {len(tr)} training rows, {len(te)} test rows', flush=True)
            print(f'   baseline (no features) test log loss {logloss(np.tile(base, (len(te), 1)), yte):.4f}', flush=True)
            ordm = fit_ordinal(Xtr, ytr, features, args.lam)
            print(f'   ordinal tables: train {ordm["loss"]:.4f}  test {logloss(predict_ordinal(ordm, Xte), yte):.4f}  ({ordm["iters"]} iterations)', flush=True)
            out[name] = {'features': [(n, c, s, mo) for n, c, s, mo in features], 'ordinal': ordm}
    np.save(f'{args.out}/tricks_models_{"+".join(groups)}.npy', out, allow_pickle=True)

if __name__ == '__main__':
    main()
