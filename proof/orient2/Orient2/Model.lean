import Mathlib.Algebra.Order.Field.Rat
import Mathlib.Algebra.Order.Ring.Abs
import Mathlib.Tactic.GCongr
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring
import Orient2.Spec

/-!
binary64 arithmetic as the filter's proof assumes it.

`Rounding` is round-to-nearest onto binary64's finite values with an
exponent range unbounded above, by the properties the proof uses: it is
monotone, odd and the identity on its values; it errs by at most u |x| plus
half the least subnormal, and a sum of two of its values by at most u |x|,
since such a sum below 2^-1022 is itself a value (Higham, "Accuracy and
Stability of Numerical Algorithms", 2nd ed., 2.1 and 2.4). These are facts
of IEEE 754 round-to-nearest that this file assumes, not proves.

`V` adds IEEE 754's infinities and NaN: an exact result of magnitude at least
`Ω`, the least that rounds past the greatest double, becomes an infinity of
its sign; the rest round by `Rounding`. Its operations and its ordered
comparison follow IEEE 754's for addition, subtraction, multiplication,
negation, absolute value and less-than. A zero is unsigned here: in these
operations a zero's sign decides nothing but the sign of a zero.
-/

namespace Orient2

/-- binary64's unit roundoff, 2^-53. -/
def u : ℚ := 1 / 2 ^ 53

/-- binary64's least positive value, the subnormal 2^-1074. -/
def eta : ℚ := 1 / 2 ^ 1074

/-- The least magnitude that rounds to an infinity: (2 - 2^-53) 2^1023. -/
def Ω : ℚ := 2 ^ 1024 - 2 ^ 970

structure Rounding where
  rnd : ℚ → ℚ
  mono : Monotone rnd
  odd : ∀ x, rnd (-x) = -rnd x
  idem : ∀ x, rnd (rnd x) = rnd x
  err : ∀ x, |rnd x - x| ≤ u * |x| + eta / 2
  errSum : ∀ a b, rnd a = a → rnd b = b → |rnd (a + b) - (a + b)| ≤ u * |a + b|

/-- Exact arithmetic meets the assumptions, so they are not contradictory. -/
def exact : Rounding where
  rnd := id
  mono := monotone_id
  odd := fun _ => rfl
  idem := fun _ => rfl
  err := fun x => by
    have : (0 : ℚ) ≤ u * |x| + eta / 2 := by
      have : (0 : ℚ) ≤ u := by norm_num [u]
      have : (0 : ℚ) ≤ eta := by norm_num [eta]
      positivity
    simpa using this
  errSum := fun a b _ _ => by
    have : (0 : ℚ) ≤ u := by norm_num [u]
    simp only [id, sub_self, abs_zero]
    positivity

inductive V where
  | fin (q : ℚ)
  | inf (neg : Bool)
  | nan
  deriving DecidableEq

namespace V

variable (R : Rounding)

def round (x : ℚ) : V :=
  if |x| < Ω then fin (R.rnd x) else inf (decide (x < 0))

def neg : V → V
  | fin a => fin (-a)
  | inf s => inf (!s)
  | nan => nan

def abs : V → V
  | fin a => fin |a|
  | inf _ => inf false
  | nan => nan

def add : V → V → V
  | fin a, fin b => round R (a + b)
  | fin _, inf s => inf s
  | inf s, fin _ => inf s
  | inf s, inf t => if s = t then inf s else nan
  | _, _ => nan

/-- x - y is x + (-y), rounding included. -/
def sub (x y : V) : V := add R x (neg y)

def mul : V → V → V
  | fin a, fin b => round R (a * b)
  | fin a, inf s => if a = 0 then nan else inf (s != decide (a < 0))
  | inf s, fin a => if a = 0 then nan else inf (s != decide (a < 0))
  | inf s, inf t => inf (s != t)
  | _, _ => nan

/-- IEEE 754's ordered less-than: false when either is a NaN. -/
def lt : V → V → Bool
  | fin a, fin b => decide (a < b)
  | inf true, fin _ => true
  | inf true, inf false => true
  | fin _, inf false => true
  | _, _ => false

end V

end Orient2
