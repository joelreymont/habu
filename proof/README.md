# Proofs

This directory holds Lean 4 proofs about Habu's numeric code. Each
subdirectory is a Lake project whose `lean-toolchain` pins its Lean, with
Mathlib fetched into its own ignored `.lake/`.

## ORIENT2

`orient2/` proves PREDICATES:ORIENT2's filter (`src/lib/predicates.f`,
ORIENT-FILTER and DECIDED) and checks the compiled ORIENT2 against Lean's
exact evaluation.

- `Orient2/Spec.lean` states ORIENT2 as the sign of
  (ax - cx)(by - cy) - (ay - cy)(bx - cx) over ℚ, which holds every finite
  binary64 value exactly, and decodes a binary64 bit pattern to its value.
- `Orient2/Model.lean` models binary64 arithmetic: a rounding that is
  monotone, odd, the identity on its values, errs by at most
  u |x| + 2^-1075 (u = 2^-53) and by at most u |x| on a sum of two of its
  values, which the file assumes as facts of IEEE 754 round-to-nearest; and
  IEEE 754's infinities and NaN, an exact result of magnitude at least
  (2 - 2^-53) 2^1023 rounding to an infinity.
- `Orient2/Filter.lean` restates the filter operation for operation and
  proves `filter_sound`: whenever the filter answers, every input is finite
  and the answer is the specification's sign, with the bound constant
  predicates.f uses (`A_bits`, `eta_bits` and `four_bits` tie the model's
  constants to the doubles the compiled filter loads). No overflow or
  underflow is assumed away: an infinity or a NaN anywhere leaves the
  filter undecided, and the bound's 4 2^-1074 covers underflow.
- The exact path (Shewchuk's expansions and the monomial sums) is not
  proved. `orient2-cases.f` runs the engine's ORIENT2 and its filter on
  neutral, near-collinear, subnormal, signed-zero, overflowing and
  nonfinite inputs and prints the FPU's mode; `Check.lean` compares every
  answer with the specification's sign computed over ℚ.

Check it from the repository root with an engine built from this tree:

```sh
cd proof/orient2
export MATHLIB_CACHE_DIR=$PWD/.lake/mathlib-cache XDG_CACHE_HOME=$PWD/.lake/xdg-cache
lake exe cache get && lake build
cd ../..
bin/hb --load proof/orient2/orient2-cases.f > /tmp/orient2-cases.txt
(cd proof/orient2 && lake exe orient2check /tmp/orient2-cases.txt)
```

`lake build` fails unless filter_sound and the constants' theorems rest only
on propext, Classical.choice and Quot.sound; the check ends `disagreements 0`
and exits 0.

## INTERPOLATION-BOUND

`triangle/` proves TRIANGLE:INTERPOLATION-BOUND (`src/lib/triangle.f`) in range
and checks the compiled word against Lean's exact value. It requires
`orient2/` for ORIENT2's binary64 model.

- `Triangle/Spec.lean` states the exact value: half the squared radius of the
  smallest circle round the corners in the metric diag(qu, qv), over ℚ, from
  the corners' dots (`half`, `ofDots`). `Triangle/Circle.lean` proves it is
  that circle's: some centre is within it of every corner (`half_centre`)
  and no centre is nearer all three (`half_least`).
- `Triangle/Model.lean` extends ORIENT2's `Rounding` by two facts of IEEE 754
  round-to-nearest, assumed: a value divided by 8 errs by at most half the
  least subnormal, and the square root of a value x ≥ 0 is correctly
  rounded, within u √x, stated as (1 - u)² x ≤ s² ≤ (1 + u)² x. `exact`
  meets them all. It adds IEEE 754's division, square root, ≤, = and
  FMATH:FMAX to `V`, a zero divisor read as +0: the word divides only by
  sums of two squares and by FMAX's answer, at least 1/2.
- `Triangle/Word.lean` restates the word operation for operation, each Forth
  word a definition (`bound`); `rightWide_bits`, `acuteWide_bits`,
  `slack_bits` and the others tie its constants to the doubles the compiled
  word loads. The engine's disassembly (aarch64) shows the same operations in
  the same order, no fused multiply-add.
- `Triangle/Bound.lean` proves `bound_spec`: for finite inputs, weights at
  least 0, each weighted side 2^-500 to 2^500 long and no coordinate
  difference along an axis of weight above 0 reaching (2 - 2^-53) 2^1023,
  the word answers a finite r with half ≤ r ≤ half (1 + 2^-47); and
  `bound_none_iff` and `inDomain_iff`: it throws exactly when an input is
  infinite or NaN or a weight is below 0. The widenings 1 + 10u and 1 + 32u
  and the bound 2^-47 are pinned there: 1 + 20u for 1 + 32u, or 1 + 6u for
  1 + 10u, fails the build. The slack 8 eta matters only outside the range:
  the build passes with it 0, and the check fails.
- Not proved: that the answer is at least half for every input, overflow and
  underflow included, and the theorem `bound_spec` needs beside the range
  that no difference overflows: corners (-1e308, 0), (1e308, 0), (0, 1) under
  qu = 1e-320, qv = 1 have weighted sides within range and answer +∞.
  `triangle-cases.f` runs the word on acute, right, obtuse, equilateral,
  needle, collinear and coincident corners in all six orders, scaled from
  2^-1100 to 2^960 under weights from 2^-1074 to 2^1002, corners near 2^1023
  under subnormal weights, and nonfinite inputs and weights below 0;
  `Check.lean` checks every answer against `half` over ℚ: at least it (or
  +∞) for every finite input, within 2^-47 of it in the theorem's range, a
  throw otherwise.

Check it from the repository root with an engine built from this tree:

```sh
cd proof/triangle
export MATHLIB_CACHE_DIR=$PWD/.lake/mathlib-cache XDG_CACHE_HOME=$PWD/.lake/xdg-cache
lake exe cache get && lake build
cd ../..
bin/hb --load proof/triangle/triangle-cases.f > /tmp/triangle-cases.txt
(cd proof/triangle && lake exe trianglecheck /tmp/triangle-cases.txt)
```

`lake build` fails unless the theorems rest only on propext, Classical.choice
and Quot.sound; the check ends `disagreements 0` and exits 0, and exits 1
without the end line triangle-cases.f writes after its last case.
