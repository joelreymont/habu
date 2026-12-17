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
