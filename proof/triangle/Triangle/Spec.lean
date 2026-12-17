import Orient2.Spec

/-!
TRIANGLE:INTERPOLATION-BOUND's specification: half the squared radius of the
smallest circle round the corners a, b, c in the metric diag(qu, qv), over ℚ,
which holds every finite binary64 value exactly. This file uses only Lean's
core, so that the checker built from it links no Mathlib; `Circle.lean`
proves the value is that circle's.

In the metric, |x|² = qu xu² + qv xv², and a corner's dot is the product of
its two sides: Da = (b - a)·(c - a), Db = (a - b)·(c - b),
Dc = (a - c)·(b - c). The squared sides are sums of two dots,
|bc|² = Db + Dc, |ca|² = Dc + Da, |ab|² = Da + Db. A corner whose dot is at
most 0 is right or obtuse, its side across the longest, and the smallest
circle has that side for a diameter: R² = |side|² / 4. Else the triangle is
acute and the smallest circle is the circumcircle,
R² = |ab|² |bc|² |ca|² / (4 G) with G = Da Db + Db Dc + Dc Da, four times the
squared area.
-/

namespace Triangle

/-- The metric's inner product of (xu, xv) and (yu, yv). -/
def inner (qu qv xu xv yu yv : Rat) : Rat := qu * xu * yu + qv * xv * yv

/-- R² / 2 from the corners' dots, as the module comment says. -/
def ofDots (da db dc : Rat) : Rat :=
  if da ≤ 0 then (db + dc) / 8
  else if db ≤ 0 then (dc + da) / 8
  else if dc ≤ 0 then (da + db) / 8
  else (da + db) * (db + dc) * (dc + da) / (8 * (da * db + db * dc + dc * da))

/-- Half the squared radius of the smallest circle round a, b and c in the
metric diag(qu, qv). -/
def half (au av bu bv cu cv qu qv : Rat) : Rat :=
  ofDots (inner qu qv (bu - au) (bv - av) (cu - au) (cv - av))
    (inner qu qv (au - bu) (av - bv) (cu - bu) (cv - bv))
    (inner qu qv (au - cu) (av - cv) (bu - cu) (bv - cv))

/-- The squared length of x - y in the metric. -/
def dist2 (qu qv xu xv yu yv : Rat) : Rat :=
  inner qu qv (xu - yu) (xv - yv) (xu - yu) (xv - yv)

end Triangle
