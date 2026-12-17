import Mathlib.Algebra.Order.Archimedean.Basic
import Mathlib.Analysis.Real.Sqrt
import Orient2.Filter

/-!
binary64 arithmetic as the bound's proof assumes it: ORIENT2's `Rounding`
(`Orient2/Model.lean`), and two more facts of IEEE 754 round-to-nearest,
assumed, not proved, as that file assumes its own:

- dividing a value by 8 errs by at most half the least subnormal, since the
  quotient is itself a value unless it is subnormal;
- the square root of a value x ≥ 0 is correctly rounded: the value
  nearest √x, so within u √x of it, √x being at least 2^-537 for every
  positive value x; stated without irrationals as
  (1 - u)² x ≤ s² ≤ (1 + u)² x for s ≥ 0. It holds of values only: a
  rational below 2^-2044 can have a subnormal root that no double is
  within u √x of.

`exact` meets every assumption, so they are not contradictory.

`V`'s operations are ORIENT2's; this file adds IEEE 754's division,
square root, ≤, = and FMATH:FMAX (maximumNumber). `V`'s zero is unsigned,
and a zero divisor is read as +0: the word divides only by sums of two
squares, which IEEE 754 never makes -0, and by FMAX's answer, at least 1/2.
-/

namespace Triangle

open Orient2

structure Rounding extends Orient2.Rounding where
  eighth : ∀ a, rnd a = a → |rnd (a / 8) - a / 8| ≤ eta / 2
  sqrt : ℚ → ℚ
  sqrt_val : ∀ x, rnd (sqrt x) = sqrt x
  sqrt_nonneg : ∀ x, rnd x = x → 0 ≤ x → 0 ≤ sqrt x
  sqrt_lo : ∀ x, rnd x = x → 0 ≤ x → (1 - u) ^ 2 * x ≤ sqrt x ^ 2
  sqrt_hi : ∀ x, rnd x = x → 0 ≤ x → sqrt x ^ 2 ≤ (1 + u) ^ 2 * x

/-- A rational within u √x of √x, for the exact model. -/
theorem exists_sqrt (x : ℚ) : ∃ s : ℚ, (0 ≤ x → 0 ≤ s ∧ (1 - u) ^ 2 * x ≤ s ^ 2 ∧
    s ^ 2 ≤ (1 + u) ^ 2 * x) := by
  have hu : (0 : ℚ) < u := by norm_num [u]
  have hu1 : u < 1 := by norm_num [u]
  rcases lt_or_ge 0 x with hx | hx
  · have hxr : (0 : ℝ) < (x : ℝ) := by exact_mod_cast hx
    have hs : 0 < Real.sqrt x := Real.sqrt_pos.mpr hxr
    have hur : (0 : ℝ) < (u : ℝ) := by exact_mod_cast hu
    have hur1 : (u : ℝ) < 1 := by exact_mod_cast hu1
    obtain ⟨s, h1, h2⟩ := exists_rat_btwn
      (show (1 - (u : ℝ)) * Real.sqrt x < (1 + (u : ℝ)) * Real.sqrt x by nlinarith)
    refine ⟨s, fun _ => ⟨?_, ?_, ?_⟩⟩
    · have : (0 : ℝ) ≤ s := by nlinarith
      exact_mod_cast this
    · have hsq := Real.sq_sqrt hxr.le
      have : ((1 - (u : ℝ)) * Real.sqrt x) ^ 2 ≤ (s : ℝ) ^ 2 := by
        apply pow_le_pow_left₀ (by nlinarith) h1.le
      have : (1 - (u : ℝ)) ^ 2 * (x : ℝ) ≤ (s : ℝ) ^ 2 := by
        rw [mul_pow, hsq] at this; exact this
      exact_mod_cast this
    · have hsq := Real.sq_sqrt hxr.le
      have h0 : (0 : ℝ) ≤ s := by nlinarith
      have : (s : ℝ) ^ 2 ≤ ((1 + (u : ℝ)) * Real.sqrt x) ^ 2 :=
        pow_le_pow_left₀ h0 h2.le 2
      have : (s : ℝ) ^ 2 ≤ (1 + (u : ℝ)) ^ 2 * (x : ℝ) := by
        rw [mul_pow, hsq] at this; exact this
      exact_mod_cast this
  · refine ⟨0, fun h => ?_⟩
    have : x = 0 := le_antisymm hx h
    subst this
    simp

/-- Exact arithmetic with a square root within u √x meets the assumptions. -/
noncomputable def exact : Rounding where
  toRounding := Orient2.exact
  eighth := fun a _ => by
    simp only [Orient2.exact, id, sub_self, abs_zero]
    unfold eta
    positivity
  sqrt := fun x => Classical.choose (exists_sqrt x)
  sqrt_val := fun _ => rfl
  sqrt_nonneg := fun x _ hx => ((Classical.choose_spec (exists_sqrt x)) hx).1
  sqrt_lo := fun x _ hx => ((Classical.choose_spec (exists_sqrt x)) hx).2.1
  sqrt_hi := fun x _ hx => ((Classical.choose_spec (exists_sqrt x)) hx).2.2

/-! The operations this word adds to ORIENT2's. -/
namespace F

open Orient2.V

variable (R : Rounding)

/-- IEEE 754's division, a zero divisor read as +0. -/
def div : V → V → V
  | fin a, fin b => if b = 0 then (if a = 0 then nan else inf (decide (a < 0)))
                    else V.round R.toRounding (a / b)
  | fin _, inf _ => fin 0
  | inf s, fin b => inf (s != decide (b < 0))
  | _, _ => nan

/-- IEEE 754's square root. -/
def sqrt : V → V
  | fin a => if 0 ≤ a then fin (R.sqrt a) else nan
  | inf false => inf false
  | _ => nan

/-- IEEE 754's ordered less-than-or-equal: false when either is a NaN. -/
def le : V → V → Bool
  | fin a, fin b => decide (a ≤ b)
  | inf true, fin _ => true
  | inf true, inf _ => true
  | fin _, inf false => true
  | inf false, inf false => true
  | _, _ => false

/-- IEEE 754's equality: false when either is a NaN. -/
def eq : V → V → Bool
  | fin a, fin b => decide (a = b)
  | inf s, inf t => decide (s = t)
  | _, _ => false

/-- FMATH:FMAX, IEEE 754-2019 maximumNumber, as fmath.f writes it: x when
x > y, y when y > x, x when they are equal, else the one that is a number,
else their sum. -/
def fmax (x y : V) : V :=
  if V.lt y x then x
  else if V.lt x y then y
  else if eq x y then x
  else if eq x x then x
  else if eq y y then y
  else V.add R.toRounding x y

end F

end Triangle
