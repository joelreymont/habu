import Triangle.Branch

/-!
The restated word's operations on finite values below 2^1010 in magnitude
give finite values: each is `fin` of its rounding.
-/

namespace Triangle

open Orient2 Orient2.V

variable (R : Rounding)

local notation "Rr" => R.toRounding

set_option exponentiation.threshold 1100 in
theorem big_lt : (2 : ℚ) ^ 1010 < Ω := by unfold Ω; norm_num

theorem round_eq {x : ℚ} (h : |x| ≤ 2 ^ 1010) : V.round Rr x = fin (R.rnd x) := by
  unfold V.round
  rw [ite_eq_left (lt_of_le_of_lt h big_lt)]

theorem add_eq {a b : ℚ} (h : |a + b| ≤ 2 ^ 1010) : add Rr (fin a) (fin b) = fin (R.rnd (a + b)) :=
  round_eq R h

theorem sub_eq {a b : ℚ} (h : |a - b| ≤ 2 ^ 1010) :
    sub Rr (fin a) (fin b) = fin (R.rnd (a - b)) := by
  unfold sub; simp only [neg]; rw [add_eq R (by rwa [← sub_eq_add_neg])]; rw [sub_eq_add_neg]

theorem sub_eq' {a b : ℚ} (h : |a - b| < Ω) :
    sub Rr (fin a) (fin b) = fin (R.rnd (a - b)) := by
  unfold sub; simp only [neg, add, V.round]; rw [← sub_eq_add_neg, ite_eq_left h]

theorem mul_eq {a b : ℚ} (h : |a * b| ≤ 2 ^ 1010) : mul Rr (fin a) (fin b) = fin (R.rnd (a * b)) :=
  round_eq R h

theorem div_eq {a b : ℚ} (hb : b ≠ 0) (h : |a / b| ≤ 2 ^ 1010) :
    F.div R (fin a) (fin b) = fin (R.rnd (a / b)) := by
  simp only [F.div, hb, ite_false]; exact round_eq R h

theorem le_eq (a b : ℚ) : F.le (fin a) (fin b) = decide (a ≤ b) := rfl

theorem eq_eq (a b : ℚ) : F.eq (fin a) (fin b) = decide (a = b) := rfl

theorem fmax_eq (a b : ℚ) : F.fmax R (fin a) (fin b) = fin (max a b) := by
  unfold F.fmax
  simp only [V.lt, F.eq]
  by_cases h1 : b < a
  · simp [h1, max_eq_left h1.le]
  · by_cases h2 : a < b
    · simp [h1, h2, max_eq_right h2.le]
    · have : a = b := le_antisymm (not_lt.mp h1) (not_lt.mp h2)
      subst this; simp

theorem sqrt_eq {a : ℚ} (h : 0 ≤ a) : F.sqrt R (fin a) = fin (R.sqrt a) := by
  simp only [F.sqrt, h, ite_true]

theorem finite_fin (a : ℚ) : finite R (fin a) = true := by
  unfold finite
  rw [mul_eq R (by simp)]
  simp [F.eq, mul_zero, Rounding.rnd_zero]

theorem neg_fin (a : ℚ) : neg (fin a) = fin (-a) := rfl

end Triangle

namespace Triangle

open Orient2 Orient2.V

variable (R : Rounding)

local notation "Rr" => R.toRounding

theorem rnd_abs (z : ℚ) : |R.rnd z| ≤ |z| * (1 + u) + eta / 2 := by
  have := R.err z
  have := abs_sub_abs_le_abs_sub (R.rnd z) z
  linarith

theorem eta_one : eta ≤ 1 := by
  have := eta_u; have := u_pos; unfold u at *; linarith

set_option exponentiation.threshold 1100 in
/-- A part: TIMES of SIDE2's difference and the weight's square root. -/
theorem part_eval {a0 a1 q : ℚ} (h0 : R.rnd a0 = a0) (h1 : R.rnd a1 = a1) (fq : R.rnd q = q)
    (hq : 0 ≤ q)
    (hd : q = 0 ∨ |a1 - a0| < Ω) (hX : |(a1 - a0) * R.sqrt q| ≤ 2 ^ 501) :
    ∃ x, times R (sub Rr (fin a1) (fin a0)) (F.sqrt R (fin q)) = fin x ∧
      Near x ((a1 - a0) * R.sqrt q) ∧ R.rnd x = x ∧ |x| ≤ 2 ^ 502 := by
  rw [sqrt_eq R hq]
  set s := R.sqrt q with hs
  have s0 : 0 ≤ s := R.sqrt_nonneg q fq hq
  have hu := u_pos
  have e0 := eta_nn
  by_cases hz : s = 0
  · refine ⟨0, ?_, ?_, Rounding.rnd_zero _, by simp⟩
    · unfold times; rw [eq_eq]; simp [hz]
    · unfold Near; rw [hz]; simp; positivity
  · have hq0 : q ≠ 0 := by
      intro h; apply hz
      have h2 : s ^ 2 ≤ (1 + u) ^ 2 * q := R.sqrt_hi q fq hq
      rw [h, mul_zero] at h2
      exact pow_eq_zero_iff two_ne_zero |>.mp (le_antisymm h2 (sq_nonneg s))
    have hd' := hd.resolve_left hq0
    have tz : F.eq (fin s) (fin 0) = false := by rw [eq_eq]; simp [hz]
    unfold times
    rw [tz, ite_eq_right (by simp), sub_eq' R hd']
    set g := R.rnd (a1 - a0) with hg
    set A := |(a1 - a0) * s| with hA
    have A0 : 0 ≤ A := abs_nonneg _
    have ge : |g - (a1 - a0)| ≤ u * |a1 - a0| := by
      have := R.errSum a1 (-a0) h1 (Rounding.float_neg _ h0)
      rw [← sub_eq_add_neg] at this; exact this
    have gs : |g * s - (a1 - a0) * s| ≤ u * A := by
      rw [← sub_mul, abs_mul, hA, abs_mul, abs_of_nonneg s0]
      exact (mul_le_mul_of_nonneg_right ge s0).trans (by rw [mul_assoc])
    have gsb : |g * s| ≤ A + u * A := by
      have := abs_sub_abs_le_abs_sub (g * s) ((a1 - a0) * s); rw [← hA] at this; linarith
    have u1 : u ≤ 1 := by unfold u; norm_num
    have uA : u * A ≤ A := mul_le_of_le_one_left A0 u1
    have b0 : |g * s| ≤ 2 * 2 ^ 501 := by linarith
    have b1 : |g * s| ≤ 2 ^ 1010 := by linarith [show (2 : ℚ) * 2 ^ 501 ≤ 2 ^ 1010 by norm_num]
    rw [mul_eq R b1]
    refine ⟨_, rfl, ?_, R.idem _, ?_⟩
    · unfold Near
      rw [← hA]
      have r := R.err (g * s)
      have t : |R.rnd (g * s) - (a1 - a0) * s| ≤ |R.rnd (g * s) - g * s| + |g * s - (a1 - a0) * s| := by
        have := abs_add_le (R.rnd (g * s) - g * s) (g * s - (a1 - a0) * s)
        rwa [sub_add_sub_cancel] at this
      have m := mul_le_mul_of_nonneg_left gsb hu.le
      have e : gam * A = u * (A + u * A) + u * A := by unfold gam; ring
      linarith
    · have r := rnd_abs R (g * s)
      have e1 := eta_one
      have b0' : |g * s| ≤ 2 ^ 501 + u * 2 ^ 501 := by
        have := mul_le_mul_of_nonneg_left hX hu.le; linarith
      have m := mul_le_mul b0' (le_refl (1 + u)) (by positivity) (by positivity)
      have num : (2 ^ 501 + u * 2 ^ 501) * (1 + u) + 1 ≤ (2 : ℚ) ^ 502 := by
        rw [u_val']; norm_num
      linarith

set_option exponentiation.threshold 1100 in
/-- DOT2 of parts at most 2^502: fin of its rounding, at most 2^1008. -/
theorem dot2_eval {x y x' y' : ℚ} (hx : |x| ≤ 2 ^ 502) (hy : |y| ≤ 2 ^ 502)
    (hx' : |x'| ≤ 2 ^ 502) (hy' : |y'| ≤ 2 ^ 502) :
    dot2 R (fin x) (fin y) (fin x') (fin y') = fin (R.rnd (R.rnd (x * x') + R.rnd (y * y'))) ∧
      |R.rnd (R.rnd (x * x') + R.rnd (y * y'))| ≤ 2 ^ 1008 := by
  have hu1 : 1 + u ≤ 2 := by unfold u; norm_num
  have hu := u_pos
  have e1 := eta_one
  have p1 : |x * x'| ≤ 2 ^ 1004 := by
    rw [abs_mul]; have := mul_le_mul hx hx' (abs_nonneg _) (by positivity); norm_num at this ⊢; linarith
  have p2 : |y * y'| ≤ 2 ^ 1004 := by
    rw [abs_mul]; have := mul_le_mul hy hy' (abs_nonneg _) (by positivity); norm_num at this ⊢; linarith
  have r1 := rnd_abs R (x * x')
  have r2 := rnd_abs R (y * y')
  have m1 := mul_le_mul p1 hu1 (by positivity) (by positivity)
  have m2 := mul_le_mul p2 hu1 (by positivity) (by positivity)
  have s : |R.rnd (x * x') + R.rnd (y * y')| ≤ 2 ^ 1006 + 1 := by
    have := abs_add_le (R.rnd (x * x')) (R.rnd (y * y'))
    have e : (2 : ℚ) ^ 1004 * 2 = 2 ^ 1005 := by norm_num
    have e' : (2 : ℚ) ^ 1005 + 2 ^ 1005 = 2 ^ 1006 := by norm_num
    linarith
  have r3 := rnd_abs R (R.rnd (x * x') + R.rnd (y * y'))
  have m3 := mul_le_mul s hu1 (by positivity) (by positivity)
  unfold dot2
  rw [mul_eq R (by linarith [show (2 : ℚ) ^ 1004 ≤ 2 ^ 1010 by norm_num]),
    mul_eq R (by linarith [show (2 : ℚ) ^ 1004 ≤ 2 ^ 1010 by norm_num]),
    add_eq R (by linarith [show (2 : ℚ) ^ 1006 + 1 ≤ 2 ^ 1010 by norm_num])]
  refine ⟨rfl, ?_⟩
  have : ((2 : ℚ) ^ 1006 + 1) * 2 + 1 ≤ 2 ^ 1008 := by norm_num
  linarith

end Triangle

namespace Triangle

open Orient2 Orient2.V

variable (R : Rounding)

local notation "Rr" => R.toRounding

theorem slack_nn : 0 ≤ slack := by unfold slack; have := eta_nn; positivity
theorem slack_le : slack ≤ 8 := by unfold slack; have := eta_one; linarith

/-- A rounding at most doubles a bound of at least 1. -/
theorem rnd_bound {z B : ℚ} (h : |z| ≤ B) (hB : 1 ≤ B) : |R.rnd z| ≤ 2 * B := by
  have := rnd_abs R z
  have hu1 : 1 + u ≤ 3 / 2 := by unfold u; norm_num
  have e1 := eta_one
  have := mul_le_mul h hu1 (by have := u_pos; positivity) (by linarith)
  linarith

set_option exponentiation.threshold 1100 in
/-- DIAMETRAL and the slack on a square at most 2^1002. -/
theorem diam_eval {l : ℚ} (h0 : 0 ≤ l) (h1 : l ≤ 2 ^ 1002) :
    add Rr (diametral R (fin l)) (fin slack) = fin (diamVal R l) := by
  have W : rightWide ≤ 2 := by unfold rightWide u; norm_num
  have W0 : 0 ≤ rightWide := by unfold rightWide; have := u_pos; positivity
  have a1 : |l * (1 / 8)| ≤ 2 ^ 1002 := by
    rw [abs_of_nonneg (by positivity)]; linarith
  have b1 := rnd_bound R a1 (by norm_num)
  set h := R.rnd (l * (1 / 8))
  have a2 : |h * rightWide| ≤ 2 * 2 ^ 1002 * 2 := by
    rw [abs_mul, abs_of_nonneg W0]; exact mul_le_mul b1 W W0 (by positivity)
  have b2 := rnd_bound R a2 (by norm_num)
  set w := R.rnd (h * rightWide)
  have a3 : |w + slack| ≤ 2 ^ 1010 := by
    have := abs_add_le w slack
    rw [abs_of_nonneg slack_nn] at this
    have := slack_le
    linarith [show (2 : ℚ) * (2 * 2 ^ 1002 * 2) + 8 ≤ 2 ^ 1010 by norm_num]
  unfold diametral
  rw [mul_eq R (by linarith [show (2 : ℚ) ^ 1002 ≤ 2 ^ 1010 by norm_num]),
    mul_eq R (by linarith [show (2 : ℚ) * 2 ^ 1002 * 2 ≤ 2 ^ 1010 by norm_num]), add_eq R a3]
  rfl

set_option exponentiation.threshold 1100 in
/-- CIRCUM and the slack, its ratios at most 2^1003 and d² / (x y) at most 4. -/
theorem circ_eval {l x y d : ℚ} (hx : 0 < x) (hy : 0 < y) (hd : 0 < d) (rx : d / x ≤ 2 ^ 1003)
    (ry : d / y ≤ 2 ^ 1003) (hW : d ^ 2 / (x * y) ≤ 4) (h0 : 0 ≤ l) (h1 : l ≤ 2 ^ 1002) :
    add Rr (circum R (fin l) (fin x) (fin y) (fin d)) (fin slack) = fin (circVal R l x y d) := by
  have hu1 : 1 + u ≤ 2 := by unfold u; norm_num
  have hu := u_pos
  have e1 := eta_one
  have e0 := eta_nn
  have vx : 0 < d / x := by positivity
  have vy : 0 < d / y := by positivity
  have dx : F.div R (fin d) (fin x) = fin (R.rnd (d / x)) :=
    div_eq R hx.ne' (by rw [abs_of_pos vx]; linarith [show (2 : ℚ) ^ 1003 ≤ 2 ^ 1010 by norm_num])
  have dy : F.div R (fin d) (fin y) = fin (R.rnd (d / y)) :=
    div_eq R hy.ne' (by rw [abs_of_pos vy]; linarith [show (2 : ℚ) ^ 1003 ≤ 2 ^ 1010 by norm_num])
  set p := R.rnd (d / x)
  set q := R.rnd (d / y)
  have pn : 0 ≤ p := R.rnd_nonneg vx.le
  have qn : 0 ≤ q := R.rnd_nonneg vy.le
  have pu := rnd_le R (d / x)
  have qu := rnd_le R (d / y)
  rw [abs_of_pos vx] at pu
  rw [abs_of_pos vy] at qu
  have pq : p * q ≤ (d / x * (1 + u) + eta / 2) * (d / y * (1 + u) + eta / 2) :=
    mul_le_mul (by linarith) (by linarith) qn (by positivity)
  have e : (d / x * (1 + u) + eta / 2) * (d / y * (1 + u) + eta / 2)
      = d ^ 2 / (x * y) * (1 + u) ^ 2 + eta / 2 * (1 + u) * (d / x) + eta / 2 * (1 + u) * (d / y)
        + eta ^ 2 / 4 := by field_simp; ring
  rw [e] at pq
  have eb := eta_big
  have t1 : eta / 2 * (1 + u) * (d / x) ≤ eta / 2 * (1 + u) * 2 ^ 1003 :=
    mul_le_mul_of_nonneg_left rx (by positivity)
  have t2 : eta / 2 * (1 + u) * (d / y) ≤ eta / 2 * (1 + u) * 2 ^ 1003 :=
    mul_le_mul_of_nonneg_left ry (by positivity)
  have t3 : d ^ 2 / (x * y) * (1 + u) ^ 2 ≤ 4 * 4 :=
    mul_le_mul hW (by nlinarith) (by positivity) (by norm_num)
  have t4 : eta / 2 * (1 + u) * 2 ^ 1003 ≤ 1 := by
    have : eta * 2 ^ 1003 ≤ 1 := by rw [eb]; unfold u; norm_num
    nlinarith
  have t5 : eta ^ 2 / 4 ≤ 1 := by nlinarith
  have pqb : p * q ≤ 19 := by linarith
  have pqa : |p * q| ≤ 19 := by rw [abs_of_nonneg (mul_nonneg pn qn)]; exact pqb
  have kb := rnd_bound R pqa (by norm_num)
  set k := R.rnd (p * q)
  have sk : |1 - k| ≤ 39 := by
    rw [abs_le] at kb ⊢; constructor <;> linarith [R.rnd_nonneg (mul_nonneg pn qn)]
  set mm := R.rnd (1 - k)
  set m := max mm (1 / 2)
  have m2 : 1 / 2 ≤ m := le_max_right _ _
  have a1 : |l * (1 / 8)| ≤ 2 ^ 1002 := by rw [abs_of_nonneg (by positivity)]; linarith
  have hb := rnd_bound R a1 (by norm_num)
  set h := R.rnd (l * (1 / 8))
  have hm : |h / m| ≤ 2 * (2 * 2 ^ 1002) := by
    rw [abs_div, abs_of_pos (by linarith : (0 : ℚ) < m), div_le_iff₀ (by linarith)]
    nlinarith [abs_nonneg h]
  have gb := rnd_bound R hm (by norm_num)
  set g := R.rnd (h / m)
  have W : acuteWide ≤ 2 := by unfold acuteWide u; norm_num
  have W0 : 0 ≤ acuteWide := by unfold acuteWide; positivity
  have a2 : |g * acuteWide| ≤ 2 * (2 * (2 * 2 ^ 1002)) * 2 := by
    rw [abs_mul, abs_of_nonneg W0]; exact mul_le_mul gb W W0 (by positivity)
  have zb := rnd_bound R a2 (by norm_num)
  set zz := R.rnd (g * acuteWide)
  have a3 : |zz + slack| ≤ 2 ^ 1010 := by
    have := abs_add_le zz slack
    rw [abs_of_nonneg slack_nn] at this
    have := slack_le
    linarith [show (2 : ℚ) * (2 * (2 * (2 * 2 ^ 1002)) * 2) + 8 ≤ 2 ^ 1010 by norm_num]
  unfold circum
  simp only []
  rw [dx, dy, mul_eq R (a := p) (b := q) (by linarith [show (19 : ℚ) ≤ 2 ^ 1010 by norm_num]),
    sub_eq R (a := 1) (b := k) (by linarith [show (39 : ℚ) ≤ 2 ^ 1010 by norm_num]), fmax_eq,
    mul_eq R (a := l) (b := 1 / 8) (by linarith [show (2 : ℚ) ^ 1002 ≤ 2 ^ 1010 by norm_num]),
    div_eq R (a := h) (b := m) (by linarith : m ≠ 0) |> fun e => e]
  · rw [mul_eq R (a := g) (b := acuteWide)
      (by linarith [show (2 : ℚ) * (2 * (2 * 2 ^ 1002)) * 2 ≤ 2 ^ 1010 by norm_num]), add_eq R a3]
    rfl
  · linarith [show (2 : ℚ) * (2 * 2 ^ 1002) ≤ 2 ^ 1010 by norm_num]

end Triangle
