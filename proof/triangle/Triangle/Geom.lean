import Mathlib.Algebra.Order.Field.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring
import Triangle.Spec

/-!
Facts of `ofDots` for the dots x, y, z at a, b, c of a triangle in some
metric, whose squared sides |ab|² = x + y, |bc|² = y + z, |ca|² = z + x are
at least 0.
-/

namespace Triangle

variable {x y z : ℚ}

/-- The acute value with G = xy + yz + zx. -/
theorem ofDots_acute (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) :
    ofDots x y z = (x + y) * (y + z) * (z + x) / (8 * (x * y + y * z + z * x)) := by
  unfold ofDots
  rw [ite_eq_right (not_le.mpr hx), ite_eq_right (not_le.mpr hy), ite_eq_right (not_le.mpr hz)]

/-- The smallest circle's diameter is at least every side. -/
theorem ofDots_ge (h0 : 0 ≤ x + y) (h1 : 0 ≤ y + z) (h2 : 0 ≤ z + x) :
    (x + y) / 8 ≤ ofDots x y z ∧ (y + z) / 8 ≤ ofDots x y z ∧ (z + x) / 8 ≤ ofDots x y z := by
  unfold ofDots
  split_ifs with ha hb hc
  · refine ⟨?_, ?_, ?_⟩ <;> linarith
  · refine ⟨?_, ?_, ?_⟩ <;> linarith
  · refine ⟨?_, ?_, ?_⟩ <;> linarith
  · push Not at ha hb hc
    have hG : 0 < x * y + y * z + z * x := by positivity
    refine ⟨?_, ?_, ?_⟩ <;> rw [div_le_div_iff₀ (by norm_num) (by positivity)] <;>
      nlinarith [mul_pos ha hb, mul_pos hb hc, mul_pos hc ha, mul_pos (mul_pos ha hb) hc]

/-- In an acute triangle the smallest circle's diameter squared is at most
4/3 of the longest side's square M. -/
theorem ofDots_le_sixth (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) {M : ℚ}
    (h0 : x + y ≤ M) (h1 : y + z ≤ M) (h2 : z + x ≤ M) : ofDots x y z ≤ M / 6 := by
  rw [ofDots_acute hx hy hz, div_le_div_iff₀ (by positivity) (by norm_num)]
  have hG : 0 < x * y + y * z + z * x := by positivity
  -- With the least dot w and the other two w + a, w + b.
  have key : ∀ w p q : ℚ, 0 < w → w ≤ p → w ≤ q →
      3 * ((w + p) * (p + q) * (q + w)) ≤ 4 * (w * p + p * q + q * w) * (p + q) := by
    intro w p q hw hp hq
    nlinarith [mul_nonneg (sub_nonneg.mpr hp) (sub_nonneg.mpr hq), mul_nonneg hw.le (sub_nonneg.mpr hp),
      mul_nonneg hw.le (sub_nonneg.mpr hq), mul_nonneg (mul_nonneg hw.le hw.le) (sub_nonneg.mpr hp),
      mul_nonneg (mul_nonneg hw.le hw.le) (sub_nonneg.mpr hq),
      mul_nonneg (mul_nonneg hw.le (sub_nonneg.mpr hp)) (sub_nonneg.mpr hq),
      mul_nonneg (mul_nonneg hw.le (sub_nonneg.mpr hp)) (sub_nonneg.mpr hp),
      mul_nonneg (mul_nonneg hw.le (sub_nonneg.mpr hq)) (sub_nonneg.mpr hq),
      mul_nonneg (mul_nonneg (sub_nonneg.mpr hp) (sub_nonneg.mpr hq)) (sub_nonneg.mpr hp),
      mul_nonneg (mul_nonneg (sub_nonneg.mpr hp) (sub_nonneg.mpr hq)) (sub_nonneg.mpr hq)]
  rcases le_total x y with hxy | hxy <;> rcases le_total y z with hyz | hyz <;>
    rcases le_total x z with hxz | hxz
  all_goals first
    | (have k := key x y z hx hxy hxz
       have m := mul_le_mul_of_nonneg_left h1 (by positivity : (0 : ℚ) ≤ 4 * (x * y + y * z + z * x))
       nlinarith)
    | (have k := key y z x hy hyz (by linarith)
       have m := mul_le_mul_of_nonneg_left h2 (by positivity : (0 : ℚ) ≤ 4 * (x * y + y * z + z * x))
       nlinarith)
    | (have k := key z x y hz (by linarith) (by linarith)
       have m := mul_le_mul_of_nonneg_left h0 (by positivity : (0 : ℚ) ≤ 4 * (x * y + y * z + z * x))
       nlinarith)

/-- A dot at a with x² ≤ t |ab|² |ca|², t ≤ 1/4: the smallest circle is
within 1/(1 - 2t) of the diameter on bc. -/
theorem ofDots_near_right (h0 : 0 ≤ x + y) (h1 : 0 ≤ y + z) (h2 : 0 ≤ z + x) {t : ℚ}
    (ht : 0 ≤ t) (_ht4 : t ≤ 1 / 4) (hd : x ^ 2 ≤ t * ((x + y) * (z + x))) :
    8 * (1 - 2 * t) * ofDots x y z ≤ y + z := by
  unfold ofDots
  split_ifs with ha hb hc
  · nlinarith
  · -- Right or obtuse at b: x ≤ t |ca|², |y| ≤ x.
    push Not at ha
    have hx : x ≤ t * (z + x) := by
      have : x ^ 2 ≤ t * x * (z + x) := by
        have := mul_le_mul_of_nonneg_left (show x + y ≤ x by linarith) (mul_nonneg ht h2)
        nlinarith
      nlinarith
    nlinarith
  · push Not at ha hb
    have hx : x ≤ t * (x + y) := by
      have : x ^ 2 ≤ t * x * (x + y) := by
        have := mul_le_mul_of_nonneg_left (show z + x ≤ x by linarith) (mul_nonneg ht h0)
        nlinarith
      nlinarith
    nlinarith
  · push Not at ha hb hc
    have hG : 0 < x * y + y * z + z * x := by positivity
    rw [mul_div_assoc', div_le_iff₀ (by positivity)]
    have e : x * y + y * z + z * x = (x + y) * (z + x) - x ^ 2 := by ring
    have hP : 0 ≤ (x + y) * (z + x) := by positivity
    have : (1 - t) * ((x + y) * (z + x)) ≤ x * y + y * z + z * x := by nlinarith
    have hyz : 0 < y + z := by linarith
    nlinarith [mul_le_mul_of_nonneg_left this (le_of_lt hyz), mul_nonneg ht hP]

/-- The acute value cleared of its denominator, G = |ab|² |ca|² - x². -/
theorem ofDots_acute_eq (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) :
    8 * ofDots x y z * ((x + y) * (z + x) - x ^ 2) = (x + y) * (y + z) * (z + x) := by
  rw [ofDots_acute hx hy hz]
  have hG : 0 < x * y + y * z + z * x := by positivity
  field_simp
  ring

/-- ofDots is the same from b: the first dot at most 0 decides. -/
theorem ofDots_rotate (h0 : 0 ≤ x + y) (_h1 : 0 ≤ y + z) (h2 : 0 ≤ z + x) :
    ofDots x y z = ofDots y z x := by
  unfold ofDots
  split_ifs <;> first | rfl | (congr 1 <;> linarith)

/-- At a corner across the longest side, up to (1 + e), of an acute
triangle, cos² is at most (1 + 3e) / 4. -/
theorem cos_quarter (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) {e : ℚ} (he : 0 ≤ e)
    (_he4 : e ≤ 1 / 4) (h0 : x + y ≤ (1 + e) * (y + z)) (h2 : z + x ≤ (1 + e) * (y + z)) :
    4 * x ^ 2 ≤ (1 + 3 * e) * ((x + y) * (z + x)) := by
  -- With P = |ab|², Q = |ca|²: 2x ≤ Q + e P, 2x ≤ P + e Q, x < P, x < Q.
  set P := x + y with hP
  set Q := z + x with hQ
  have hyz : y + z = P + Q - 2 * x := by rw [hP, hQ]; ring
  rw [hyz] at h0 h2
  have hP0 : 0 ≤ P := by linarith
  have hQ0 : 0 ≤ Q := by linarith
  have a1 : 2 * x ≤ Q + e * P := by
    have m : (1 + e) * (2 * x - Q - e * P) ≤ 0 := by nlinarith [mul_nonneg (mul_nonneg he he) hP0]
    by_contra hc
    push Not at hc
    have := mul_pos (by linarith : (0 : ℚ) < 1 + e) (by linarith : 0 < 2 * x - Q - e * P)
    linarith
  have a2 : 2 * x ≤ P + e * Q := by
    have m : (1 + e) * (2 * x - P - e * Q) ≤ 0 := by nlinarith [mul_nonneg (mul_nonneg he he) hQ0]
    by_contra hc
    push Not at hc
    have := mul_pos (by linarith : (0 : ℚ) < 1 + e) (by linarith : 0 < 2 * x - P - e * Q)
    linarith
  have xP : x < P := by linarith
  have xQ : x < Q := by linarith
  rcases le_total Q P with hqp | hpq
  · rcases le_total (e * P) Q with h | h
    · -- (2x)² ≤ (Q + eP)² ≤ P Q (1 + 3e).
      have s : (2 * x) ^ 2 ≤ (Q + e * P) ^ 2 := pow_le_pow_left₀ (by linarith) a1 2
      nlinarith [mul_le_mul_of_nonneg_left h (le_of_lt (by linarith : (0 : ℚ) < Q)),
        mul_le_mul_of_nonneg_left hqp (le_of_lt (by linarith : (0 : ℚ) < Q)),
        mul_le_mul_of_nonneg_left h (mul_nonneg he (le_of_lt (by linarith : (0 : ℚ) < P)))]
    · nlinarith [mul_lt_mul'' xQ xQ hx.le hx.le, mul_le_mul_of_nonneg_left h (le_of_lt (by linarith : (0 : ℚ) < Q))]
  · rcases le_total (e * Q) P with h | h
    · have s : (2 * x) ^ 2 ≤ (P + e * Q) ^ 2 := pow_le_pow_left₀ (by linarith) a2 2
      nlinarith [mul_le_mul_of_nonneg_left h (le_of_lt (by linarith : (0 : ℚ) < P)),
        mul_le_mul_of_nonneg_left hpq (le_of_lt (by linarith : (0 : ℚ) < P)),
        mul_le_mul_of_nonneg_left h (mul_nonneg he (le_of_lt (by linarith : (0 : ℚ) < Q)))]
    · nlinarith [mul_lt_mul'' xP xP hx.le hx.le, mul_le_mul_of_nonneg_left h (le_of_lt (by linarith : (0 : ℚ) < P))]

end Triangle
