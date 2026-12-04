#!/usr/bin/env python3
"""Writes cases.f, random B-spline curves and surfaces with their exact
values, for src/lib/bspline-test.f.

Run from this directory: python3 cases.py > cases.f

Knots and point coordinates are integers, weights quarters (n/4, n in
1..16) and parameters 1024ths, so every input is a binary64 exactly. The
reference evaluates each spline in exact rationals by the Cox-de Boor basis
recursion, not de Boor's algorithm, with the half-open spans
k_i <= t < k_(i+1) and, at the range's end, the last nonempty span; the
derivative is p (N_(i,p-1)/(k_(i+p) - k_i) - N_(i+1,p-1)/(k_(i+p+1) -
k_(i+1))) and a rational one the quotient rule. Each value is rounded once
to the nearest binary64. A periodic spline is the open one, a parameter
outside [k_p, k_n] first moved into [k_p, k_n) by whole periods.

The stream, one integer per cell, is a count of curves, each
   0 p periodic rational c n, c knots, 3n coordinates, n weight numerators
   when rational, m, then m times: t numerator, x y z dx dy dz bits,
then a count of surfaces, each
   pu pv uperiodic vperiodic rational cu cv nu nv, cu knots, cv knots,
   3 nu nv coordinates, nu nv weight numerators when rational, m, then
   m times: u and v numerators, x y z, S_u, S_v bits.
"""

import random
import struct
from fractions import Fraction as F

SEED = 10170
CURVES = 64
SURFACES = 32


def bits(x):
    return struct.unpack("<q", struct.pack("<d", float(x)))[0]


class Knots:
    """Flat knots of degree p as KNOTS! takes them: n = c - p - 1 poles over
    [k_p, k_n], which a periodic spline repeats every period."""

    def __init__(self, flat, p, periodic):
        self.flat, self.p, self.periodic = flat, p, periodic
        self.n = len(flat) - p - 1
        self.lo, self.hi = flat[p], flat[self.n]
        self.period = self.hi - self.lo

    def knot(self, j):
        return F(self.flat[j])

    def wrap(self, t):
        if not self.periodic or self.lo <= t <= self.hi:
            return t
        k = -((t - self.lo) // self.period)
        return t + k * self.period

    def bases(self, t):
        """(j, N_j(t), N_j'(t)) for each basis j that may be nonzero."""
        p = self.p
        last = t == self.hi
        if last:
            s = max(i for i in range(len(self.flat) - 1)
                    if self.knot(i) < self.hi
                    and self.knot(i + 1) == self.hi)

        def basis(i, d):
            if d == 0:
                if last:
                    return F(1) if i == s else F(0)
                return F(1) if self.knot(i) <= t < self.knot(i + 1) else F(0)
            a = self.knot(i + d) - self.knot(i)
            b = self.knot(i + d + 1) - self.knot(i + 1)
            v = F(0)
            if a:
                v += (t - self.knot(i)) / a * basis(i, d - 1)
            if b:
                v += (self.knot(i + d + 1) - t) / b * basis(i + 1, d - 1)
            return v

        def slope(i):
            a = self.knot(i + p) - self.knot(i)
            b = self.knot(i + p + 1) - self.knot(i + 1)
            v = F(0)
            if a:
                v += p * basis(i, p - 1) / a
            if b:
                v -= p * basis(i + 1, p - 1) / b
            return v

        out = []
        for j in range(self.n):
            if self.knot(j + p + 1) < t or self.knot(j) > t:
                continue
            out.append((j, basis(j, p), slope(j)))
        return out


def flat_knots(rng, p, n):
    """n + p + 1 integer knots, sometimes repeated, clamped or not."""
    c = n + p + 1
    if rng.random() < 0.5:
        inner = sorted(rng.randint(1, 2 * n) for _ in range(c - 2 * p - 2))
        end = 2 * n + rng.randint(1, 3)
        flat = [0] * (p + 1) + cap(inner, p) + [end] * (p + 1)
        flat += [end] * (c - len(flat))
        return flat[:c]
    flat = sorted(rng.randint(-5, 4 * n) for _ in range(c))
    while flat[p] == flat[n]:
        flat = sorted(rng.randint(-5, 4 * n) for _ in range(c))
    return flat


def cap(knots, p):
    """At most p + 1 copies of a knot, so a span keeps its neighbours."""
    out = []
    for k in knots:
        if out.count(k) < p + 1:
            out.append(k)
    return out


def params(rng, kn, count):
    lo, hi = kn.lo, kn.hi
    ts = [lo, hi]
    inner = [k for k in kn.flat if lo < k < hi]
    if inner:
        ts.append(rng.choice(inner))
    while len(ts) < count:
        ts.append(F(rng.randint(lo * 1024, hi * 1024), 1024))
    if kn.periodic:
        ts.append(ts[-1] + rng.choice([-2, -1, 1, 3]) * kn.period)
    return [F(t) for t in ts]


def curve_case(rng):
    p = rng.randint(1, 5)
    periodic = rng.random() < 1 / 3
    rational = rng.random() < 1 / 2
    kn = Knots(flat_knots(rng, p, rng.randint(p + 1, p + 6)), p,
               periodic)
    n = kn.n
    pts = [[rng.randint(-50, 50) for _ in range(3)] for _ in range(n)]
    wts = [rng.randint(1, 16) for _ in range(n)]
    out = [0, p, int(periodic), int(rational), len(kn.flat), n]
    out += kn.flat + [c for pt in pts for c in pt]
    if rational:
        out += wts
    ts = params(rng, kn, 5)
    out.append(len(ts))
    for t in ts:
        u = kn.wrap(t)
        a, da, w, dw = [F(0)] * 3, [F(0)] * 3, F(0), F(0)
        for i, nb, nd in kn.bases(u):
            wi = F(wts[i], 4) if rational else F(1)
            for c in range(3):
                a[c] += nb * wi * pts[i][c]
                da[c] += nd * wi * pts[i][c]
            w += nb * wi
            dw += nd * wi
        pt = [x / w for x in a]
        der = [(da[c] - dw * pt[c]) / w for c in range(3)]
        out.append(int(t * 1024))
        out += [bits(x) for x in pt + der]
    return out


def surface_case(rng):
    pu, pv = rng.randint(1, 4), rng.randint(1, 4)
    uper, vper = rng.random() < 1 / 3, rng.random() < 1 / 3
    rational = rng.random() < 1 / 2
    ku = Knots(flat_knots(rng, pu, rng.randint(pu + 1, pu + 3)), pu,
               uper)
    kv = Knots(flat_knots(rng, pv, rng.randint(pv + 1, pv + 3)), pv,
               vper)
    nu, nv = ku.n, kv.n
    pts = [[rng.randint(-50, 50) for _ in range(3)] for _ in range(nu * nv)]
    wts = [rng.randint(1, 16) for _ in range(nu * nv)]
    out = [pu, pv, int(uper), int(vper), int(rational), len(ku.flat),
           len(kv.flat), nu, nv]
    out += ku.flat + kv.flat + [c for pt in pts for c in pt]
    if rational:
        out += wts
    us, vs = params(rng, ku, 4), params(rng, kv, 4)
    m = min(len(us), len(vs))
    out.append(m)
    for t, s in zip(us[:m], vs[:m]):
        bu, bv = ku.bases(ku.wrap(t)), kv.bases(kv.wrap(s))
        a = [[F(0)] * 4 for _ in range(3)]  # A, A_u, A_v as x y z w
        for ju, nu_b, nu_d in bu:
            for jv, nv_b, nv_d in bv:
                idx = ju * nv + jv
                wi = F(wts[idx], 4) if rational else F(1)
                hom = [wi * c for c in pts[idx]] + [wi]
                for c in range(4):
                    a[0][c] += nu_b * nv_b * hom[c]
                    a[1][c] += nu_d * nv_b * hom[c]
                    a[2][c] += nu_b * nv_d * hom[c]
        w = a[0][3]
        pt = [a[0][c] / w for c in range(3)]
        su = [(a[1][c] - a[1][3] * pt[c]) / w for c in range(3)]
        sv = [(a[2][c] - a[2][3] * pt[c]) / w for c in range(3)]
        out += [int(t * 1024), int(s * 1024)]
        out += [bits(x) for x in pt + su + sv]
    return out


def main():
    rng = random.Random(SEED)
    cells = [CURVES]
    for _ in range(CURVES):
        cells += curve_case(rng)
    cells.append(SURFACES)
    for _ in range(SURFACES):
        cells += surface_case(rng)
    print("\\ cases.f - written by cases.py (python3 cases.py > cases.f):")
    print("\\ random B-spline curves and surfaces with their exact values,")
    print("\\ in the stream cases.py's docstring states.")
    print("package BSPLINE-CASES")
    print("public")
    print("create STREAM")
    line = []
    for c in cells:
        line.append(f"{c} ," if -2**31 < c < 2**31 else f"${c & (2**64 - 1):X} ,")
        if len(" ".join(line)) > 68:
            print("  " + " ".join(line[:-1]))
            line = line[-1:]
    if line:
        print("  " + " ".join(line))
    print(f"{len(cells)} constant STREAM-CELLS")
    print(";package")


main()
