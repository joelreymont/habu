import Mathlib.Tactic.LinearCombination
import Triangle.Error
import Triangle.Geom

/-!
SMALLEST's branches at corner a, over ℚ, while each scaled side's square is
2^-1001 to 2^1001: the computed squared sides and dots within the bounds of
`Error.lean` of the exact ones, x y z the exact dots at a b c. Each branch's
answer, the slack added, is at least ofDots x y z / (1 - u)² and at most
ofDots x y z (1 + 2^-47) / (1 + u)²; the square root's error is the
(1 ± u)².
-/

namespace Triangle

open Orient2

variable (R : Rounding)

/-- The exact and computed values at corner a. -/
structure Corner where
  x : ℚ
  y : ℚ
  z : ℚ
  l0 : ℚ
  l1 : ℚ
  l2 : ℚ
  da : ℚ
  db : ℚ
  dc : ℚ
  lo0 : lo ≤ x + y
  lo1 : lo ≤ y + z
  lo2 : lo ≤ z + x
  hi0 : x + y ≤ hi
  hi1 : y + z ≤ hi
  hi2 : z + x ≤ hi
  e0 : |l0 - (x + y)| ≤ epsL * (x + y)
  e1 : |l1 - (y + z)| ≤ epsL * (y + z)
  e2 : |l2 - (z + x)| ≤ epsL * (z + x)
  ea : (da - x) ^ 2 ≤ epsL ^ 2 * ((x + y) * (z + x))
  eb : (db - y) ^ 2 ≤ epsL ^ 2 * ((y + z) * (x + y))
  ec : (dc - z) ^ 2 ≤ epsL ^ 2 * ((z + x) * (y + z))
  v0 : R.rnd l0 = l0
  v1 : R.rnd l1 = l1
  v2 : R.rnd l2 = l2

/-- The same triangle seen from b. -/
def Corner.rotate {R : Rounding} (C : Corner R) : Corner R where
  x := C.y
  y := C.z
  z := C.x
  l0 := C.l1
  l1 := C.l2
  l2 := C.l0
  da := C.db
  db := C.dc
  dc := C.da
  lo0 := C.lo1
  lo1 := C.lo2
  lo2 := C.lo0
  hi0 := C.hi1
  hi1 := C.hi2
  hi2 := C.hi0
  e0 := C.e1
  e1 := C.e2
  e2 := C.e0
  ea := C.eb
  eb := C.ec
  ec := C.ea
  v0 := C.v1
  v1 := C.v2
  v2 := C.v0

/-- DIAMETRAL, then the slack added. -/
def diamVal (l : ℚ) : ℚ := R.rnd (R.rnd (R.rnd (l * (1 / 8)) * rightWide) + slack)

/-- CIRCUM, then the slack added: m is FMAX (1 - k) (1/2). -/
def circVal (l x y d : ℚ) : ℚ :=
  R.rnd (R.rnd (R.rnd (R.rnd (l * (1 / 8)) /
    max (R.rnd (1 - R.rnd (R.rnd (d / x) * R.rnd (d / y)))) (1 / 2)) * acuteWide) + slack)

theorem rnd_ge (x : ℚ) : x - u * |x| - eta / 2 ≤ R.rnd x := by
  have := (abs_le.mp (R.err x)).1; linarith

theorem rnd_le (x : ℚ) : R.rnd x ≤ x + u * |x| + eta / 2 := by
  have := (abs_le.mp (R.err x)).2; linarith

theorem eighth_ge (l : ℚ) (hl : R.rnd l = l) : l / 8 - eta / 2 ≤ R.rnd (l * (1 / 8)) := by
  have h := R.eighth l hl
  rw [show l * (1 / 8) = l / 8 by ring]
  have := (abs_le.mp h).1; linarith

theorem eighth_le (l : ℚ) (hl : R.rnd l = l) : R.rnd (l * (1 / 8)) ≤ l / 8 + eta / 2 := by
  have h := R.eighth l hl
  rw [show l * (1 / 8) = l / 8 by ring]
  have := (abs_le.mp h).2; linarith

/-- The answer after the slack is at least its operand. -/
theorem slack_ge (z : ℚ) : R.rnd (R.rnd z) ≤ R.rnd (R.rnd z + slack) := by
  apply R.mono
  have : (0 : ℚ) ≤ slack := by unfold slack; have := eta_nn; positivity
  linarith

theorem lo_le_one : lo ≤ 1 := by
  unfold lo; rw [div_le_one (by positivity)]; exact one_le_pow₀ (by norm_num)

/-- eta beside a square at least lo: eta ≤ L u / 2^19. -/
theorem eta_rel {L : ℚ} (h : lo ≤ L) : eta ≤ L * (u / 2 ^ 19) := by
  have := eta_lo
  have : lo * (u / 2 ^ 19) ≤ L * (u / 2 ^ 19) :=
    mul_le_mul_of_nonneg_right h (by have := u_pos; positivity)
  linarith

/-- Diametral, sound: a dot at most 0 at a. -/
theorem diam_sound (C : Corner R) (hd : C.da ≤ 0) :
    ofDots C.x C.y C.z ≤ (1 - u) ^ 2 * diamVal R C.l1 := by
  have h0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have h1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have h2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  have hu := u_pos
  have hε : epsL ^ 2 ≤ 1 / 4 := by unfold epsL; rw [u_val']; norm_num
  -- 8 (1 - 2 epsL²) E ≤ |bc|².
  have hE : 8 * (1 - 2 * epsL ^ 2) * ofDots C.x C.y C.z ≤ C.y + C.z := by
    rcases le_or_gt C.x 0 with hx | hx
    · have e : ofDots C.x C.y C.z = (C.y + C.z) / 8 := by unfold ofDots; rw [ite_eq_left hx]
      rw [e]
      have : 0 ≤ epsL ^ 2 := sq_nonneg _
      nlinarith
    · apply ofDots_near_right h0 h1 h2 (sq_nonneg _) hε
      have : C.x ≤ C.x - C.da := by linarith
      have s : C.x ^ 2 ≤ (C.da - C.x) ^ 2 := by nlinarith
      exact s.trans C.ea
  -- The answer's chain of roundings.
  set h := R.rnd (C.l1 * (1 / 8)) with hh
  set w := R.rnd (h * rightWide) with hw
  have hL := (abs_le.mp C.e1).1
  have hh' := eighth_ge R C.l1 C.v1
  have hw' := rnd_ge R (h * rightWide)
  have hf : w ≤ diamVal R C.l1 := by
    unfold diamVal
    have := slack_ge R (h * rightWide)
    rw [← hw, R.idem] at this
    exact this
  have el := eta_rel C.lo1
  have hpos : 0 ≤ h * rightWide := by
    unfold rightWide
    have : 0 ≤ h := by
      have : 0 ≤ C.l1 * (1 / 8) := by
        have : 0 ≤ C.l1 := by unfold epsL at hL; rw [u_val'] at hL; linarith
        positivity
      exact R.rnd_nonneg this
    positivity
  rw [abs_of_nonneg hpos] at hw'
  set L := C.y + C.z
  set E := ofDots C.x C.y C.z
  have hL0 : 0 ≤ L := h1
  -- w ≥ ((1 - epsL) L / 8 - eta / 2) (1 + 10u) (1 - u) - eta / 2.
  have hw2 : ((1 - epsL) * L / 8 - eta / 2) * rightWide * (1 - u) - eta / 2 ≤ w := by
    have a : (1 - epsL) * L / 8 - eta / 2 ≤ h := by linarith
    have b : ((1 - epsL) * L / 8 - eta / 2) * rightWide ≤ h * rightWide :=
      mul_le_mul_of_nonneg_right a (by unfold rightWide; positivity)
    have c := mul_le_mul_of_nonneg_right b (by unfold u; norm_num : (0 : ℚ) ≤ 1 - u)
    nlinarith
  have hf' : (1 - u) ^ 2 * w ≤ (1 - u) ^ 2 * diamVal R C.l1 :=
    mul_le_mul_of_nonneg_left hf (sq_nonneg _)
  -- E ≤ L / (8 (1 - 2 epsL²)) ≤ (1 - u)² w.
  have key : L / (8 * (1 - 2 * epsL ^ 2)) ≤ (1 - u) ^ 2 * w := by
    have h12 : 0 < 1 - 2 * epsL ^ 2 := by linarith
    rw [div_le_iff₀ (by linarith)]
    have K : 0 ≤ (1 - u) ^ 2 * (8 * (1 - 2 * epsL ^ 2)) := by positivity
    have m := mul_le_mul_of_nonneg_left hw2 K
    have num : L ≤ (1 - u) ^ 2 * (8 * (1 - 2 * epsL ^ 2)) *
        (((1 - epsL) * L / 8 - eta / 2) * rightWide * (1 - u) - eta / 2) := by
      unfold rightWide epsL
      rw [u_val'] at el ⊢
      ring_nf
      ring_nf at el
      linarith
    calc L ≤ _ := num
      _ ≤ _ := m
      _ = (1 - u) ^ 2 * w * (8 * (1 - 2 * epsL ^ 2)) := by ring
  have hE' : E ≤ L / (8 * (1 - 2 * epsL ^ 2)) := by
    rw [le_div_iff₀ (by nlinarith)]; linarith
  linarith

/-- Diametral, tight. -/
theorem diam_tight (C : Corner R) :
    (1 + u) ^ 2 * diamVal R C.l1 ≤ ofDots C.x C.y C.z * (1 + 1 / 2 ^ 47) := by
  have h0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have h1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have h2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  have hu := u_pos
  have hE := (ofDots_ge h0 h1 h2).2.1
  have hL := (abs_le.mp C.e1).2
  have hL' := (abs_le.mp C.e1).1
  have el := eta_rel C.lo1
  have e0 := eta_nn
  set h := R.rnd (C.l1 * (1 / 8)) with hh
  set w := R.rnd (h * rightWide) with hw
  have l1nn : 0 ≤ C.l1 := by unfold epsL at hL'; rw [u_val'] at hL'; linarith
  have hnn : 0 ≤ h := R.rnd_nonneg (by positivity)
  have wnn : 0 ≤ h * rightWide := by unfold rightWide; positivity
  have hh' := eighth_le R C.l1 C.v1
  have hw' := rnd_le R (h * rightWide)
  rw [abs_of_nonneg wnn] at hw'
  have wpos : 0 ≤ w := R.rnd_nonneg wnn
  have spos : 0 ≤ w + slack := by unfold slack; positivity
  have hf := rnd_le R (w + slack)
  rw [abs_of_nonneg spos] at hf
  unfold diamVal
  rw [← hh, ← hw]
  set L := C.y + C.z
  set E := ofDots C.x C.y C.z
  -- Chain the upper bounds.
  have a : h * rightWide ≤ ((1 + epsL) * L / 8 + eta / 2) * rightWide :=
    mul_le_mul_of_nonneg_right (by linarith) (by unfold rightWide; positivity)
  have b : w ≤ ((1 + epsL) * L / 8 + eta / 2) * rightWide * (1 + u) + eta / 2 := by nlinarith
  have c : R.rnd (w + slack) ≤
      (((1 + epsL) * L / 8 + eta / 2) * rightWide * (1 + u) + eta / 2 + slack) * (1 + u) + eta / 2 := by
    nlinarith
  have d := mul_le_mul_of_nonneg_left c (sq_nonneg (1 + u))
  have num : (1 + u) ^ 2 * ((((1 + epsL) * L / 8 + eta / 2) * rightWide * (1 + u) + eta / 2 + slack)
      * (1 + u) + eta / 2) ≤ L / 8 * (1 + 1 / 2 ^ 47) := by
    unfold rightWide epsL slack
    rw [u_val'] at el ⊢
    ring_nf; ring_nf at el
    linarith
  have f : L / 8 * (1 + 1 / 2 ^ 47) ≤ E * (1 + 1 / 2 ^ 47) :=
    mul_le_mul_of_nonneg_right hE (by positivity)
  linarith

/-- CIRCUM's m, FMAX (1 - k) (1/2). -/
def circM (x y d : ℚ) : ℚ := max (R.rnd (1 - R.rnd (R.rnd (d / x) * R.rnd (d / y)))) (1 / 2)

theorem circVal_eq (l x y d : ℚ) :
    circVal R l x y d = R.rnd (R.rnd (R.rnd (R.rnd (l * (1 / 8)) / circM R x y d) * acuteWide)
      + slack) := rfl

/-- CIRCUM after the slack, from a bound B on m. -/
theorem circ_final (C : Corner R) {x y d B : ℚ} (hB : 1 / 2 ≤ B) (hB2 : B ≤ 2)
    (hm : circM R x y d ≤ B) :
    C.l1 * acuteWide * (1 - u) ^ 4 * (1 - u / 1024) / (8 * B) ≤
      (1 - u) ^ 2 * circVal R C.l1 x y d := by
  have hu := u_pos
  have e0 := eta_nn
  have el := eta_rel C.lo1
  have hL' := (abs_le.mp C.e1).1
  have h1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  set L := C.y + C.z
  have l1L : (1 - epsL) * L ≤ C.l1 := by linarith
  have hmpos : 1 / 2 ≤ circM R x y d := le_max_right _ _
  rw [circVal_eq]
  set m := circM R x y d
  set h := R.rnd (C.l1 * (1 / 8)) with hh
  have hh' := eighth_ge R C.l1 C.v1
  -- h / m ≥ (l1/8 - eta/2) / B.
  set X := (C.l1 / 8 - eta / 2) / B with hX
  have Xnn : 0 ≤ X := by
    have : eta / 2 ≤ C.l1 / 8 := by
      unfold epsL at l1L; rw [u_val'] at l1L el; nlinarith
    rw [hX]; apply div_nonneg (by linarith) (by linarith)
  have hX1 : X ≤ h / m := by
    rw [hX, div_le_div_iff₀ (by linarith) (by linarith)]
    have : 0 ≤ C.l1 / 8 - eta / 2 := by
      have := mul_nonneg Xnn (by linarith : (0 : ℚ) ≤ B)
      rw [hX, div_mul_cancel₀ _ (by linarith)] at this; exact this
    nlinarith
  set g := R.rnd (h / m) with hg
  have hg' := rnd_ge R (h / m)
  have hmn : 0 ≤ h / m := le_trans Xnn hX1
  rw [abs_of_nonneg hmn] at hg'
  have gnn : 0 ≤ g := R.rnd_nonneg hmn
  have gw : 0 ≤ g * acuteWide := by unfold acuteWide; positivity
  have hz := rnd_ge R (g * acuteWide)
  rw [abs_of_nonneg gw] at hz
  have hs := slack_ge R (g * acuteWide)
  rw [R.idem] at hs
  set zz := R.rnd (g * acuteWide)
  -- res ≥ ((X (1 - u) - eta/2) W2 (1 - u) - eta/2).
  have u1 : (0 : ℚ) ≤ 1 - u := by unfold u; norm_num
  have a : X * (1 - u) - eta / 2 ≤ g := by
    have := mul_le_mul_of_nonneg_right hX1 u1
    linarith
  have b : (X * (1 - u) - eta / 2) * acuteWide ≤ g * acuteWide :=
    mul_le_mul_of_nonneg_right a (by unfold acuteWide; positivity)
  have c : (X * (1 - u) - eta / 2) * acuteWide * (1 - u) - eta / 2 ≤ zz := by
    have := mul_le_mul_of_nonneg_right b u1
    linarith
  have d := mul_le_mul_of_nonneg_left (c.trans hs) (sq_nonneg (1 - u))
  refine le_trans ?_ d
  -- l1 = 8 (X B + eta / 2); eta ≤ l1 u / 2^18 ≤ 16 B X u / 2^18 + ...
  have hl1 : C.l1 = 8 * (X * B + eta / 2) := by
    rw [hX, div_mul_cancel₀ _ (by linarith)]; ring
  have el2 : eta ≤ X * (u / 2 ^ 13) := by
    have : L ≤ 2 * C.l1 := by unfold epsL at l1L; rw [u_val'] at l1L; linarith
    have e1 : eta ≤ 2 * C.l1 * (u / 2 ^ 19) := by
      have := mul_le_mul_of_nonneg_right this (by positivity : (0 : ℚ) ≤ u / 2 ^ 19)
      linarith
    rw [hl1] at e1
    have : X * B ≤ X * 2 := mul_le_mul_of_nonneg_left hB2 Xnn
    rw [u_val'] at e1 ⊢
    ring_nf at e1 this ⊢
    linarith
  rw [hl1, show 8 * (X * B + eta / 2) * acuteWide * (1 - u) ^ 4 * (1 - u / 1024) / (8 * B)
      = (X + eta / (2 * B)) * acuteWide * (1 - u) ^ 4 * (1 - u / 1024) by field_simp]
  have eB : eta / (2 * B) ≤ eta := by
    rw [div_le_iff₀ (by linarith)]; nlinarith
  unfold acuteWide
  rw [u_val'] at el2 ⊢
  have eB' := mul_le_mul_of_nonneg_right eB
    (by norm_num : (0 : ℚ) ≤ (1 + 32 * (1 / 9007199254740992)) * (1 - 1 / 9007199254740992) ^ 4 *
      (1 - 1 / 9007199254740992 / 1024))
  ring_nf at el2 eB' ⊢
  nlinarith

/-- The computed squares within (1 ± epsL) of the exact ones. -/
theorem Corner.lb0 (C : Corner R) : (1 - epsL) * (C.x + C.y) ≤ C.l0 := by
  have := (abs_le.mp C.e0).1; linarith
theorem Corner.ub0 (C : Corner R) : C.l0 ≤ (1 + epsL) * (C.x + C.y) := by
  have := (abs_le.mp C.e0).2; linarith
theorem Corner.lb1 (C : Corner R) : (1 - epsL) * (C.y + C.z) ≤ C.l1 := by
  have := (abs_le.mp C.e1).1; linarith
theorem Corner.ub1 (C : Corner R) : C.l1 ≤ (1 + epsL) * (C.y + C.z) := by
  have := (abs_le.mp C.e1).2; linarith
theorem Corner.lb2 (C : Corner R) : (1 - epsL) * (C.z + C.x) ≤ C.l2 := by
  have := (abs_le.mp C.e2).1; linarith
theorem Corner.ub2 (C : Corner R) : C.l2 ≤ (1 + epsL) * (C.z + C.x) := by
  have := (abs_le.mp C.e2).2; linarith

theorem epsL_val : epsL = 1537 / 256 / 9007199254740992 := by unfold epsL; rw [u_val']; ring

theorem epsL_small : epsL ≤ 1 / 1000 := by rw [epsL_val]; norm_num

/-- m, FMAX (1 - k) (1/2), is at most 1 + 2u when k ≥ 0. -/
theorem circM_le_one (x y d : ℚ) (hk : 0 ≤ R.rnd (R.rnd (d / x) * R.rnd (d / y))) :
    circM R x y d ≤ 1 + 2 * u := by
  unfold circM
  set k := R.rnd (R.rnd (d / x) * R.rnd (d / y))
  have hu := u_pos
  apply max_le _ (by linarith)
  rcases le_or_gt 0 (1 - k) with h | h
  · have := rnd_le R (1 - k)
    rw [abs_of_nonneg h] at this
    have e : eta ≤ u := by
      have := eta_lo; have := lo_le_one; have := lo_pos
      have : lo * (u / 2 ^ 19) ≤ u / 2 ^ 19 := by nlinarith
      linarith
    nlinarith
  · have := R.mono h.le
    rw [Rounding.rnd_zero] at this
    linarith

/-- k ≥ 0 when d, x, y > 0. -/
theorem k_nonneg {x y d : ℚ} (hx : 0 < x) (hy : 0 < y) (hd : 0 < d) :
    0 ≤ R.rnd (R.rnd (d / x) * R.rnd (d / y)) :=
  R.rnd_nonneg (mul_nonneg (R.rnd_nonneg (by positivity)) (R.rnd_nonneg (by positivity)))

/-- Circum, sound when the exact triangle is right or obtuse. -/
theorem circ_sound_obtuse (C : Corner R) (h0 : C.l0 ≤ C.l1) (h2 : C.l2 ≤ C.l1) (hd : 0 < C.da)
    (hn : C.x ≤ 0 ∨ C.y ≤ 0 ∨ C.z ≤ 0) :
    ofDots C.x C.y C.z ≤ (1 - u) ^ 2 * circVal R C.l1 C.l2 C.l0 C.da := by
  have hu := u_pos
  have he := epsL_small
  have p0 := C.lb0
  have p1 := C.lb1
  have p2 := C.lb2
  have q0 : 0 < C.x + C.y := lt_of_lt_of_le lo_pos C.lo0
  have q2 : 0 < C.z + C.x := lt_of_lt_of_le lo_pos C.lo2
  have l0p : 0 < C.l0 := by nlinarith
  have l2p : 0 < C.l2 := by nlinarith
  have hm := circM_le_one R C.l2 C.l0 C.da (k_nonneg R l2p l0p hd)
  have fin := circ_final R C (B := 1 + 2 * u) (by linarith) (by unfold u; norm_num) hm
  refine le_trans ?_ fin
  -- E is a side's square over 8, at most l1 / (8 (1 - epsL)).
  have hE : 8 * (1 - epsL) * ofDots C.x C.y C.z ≤ C.l1 := by
    unfold ofDots
    split_ifs with ha hb hc
    · nlinarith
    · nlinarith
    · nlinarith
    · exfalso; rcases hn with h | h | h <;> linarith
  have l1n : 0 ≤ C.l1 := by nlinarith
  rw [le_div_iff₀ (by unfold u; norm_num)]
  have num : 8 * (1 + 2 * u) ≤ 8 * (1 - epsL) * (acuteWide * (1 - u) ^ 4 * (1 - u / 1024)) := by
    unfold acuteWide; rw [epsL_val, u_val']; norm_num
  have E0 : 0 ≤ ofDots C.x C.y C.z := by
    have := (ofDots_ge q0.le (le_trans lo_pos.le C.lo1) q2.le).1; linarith
  have := mul_le_mul_of_nonneg_left num E0
  nlinarith [mul_le_mul_of_nonneg_left hE
    (by unfold acuteWide; rw [u_val']; norm_num : (0 : ℚ) ≤ acuteWide * (1 - u) ^ 4 * (1 - u / 1024))]

theorem eta_u : eta ≤ u / 2 ^ 19 := by
  have h1 := eta_lo; have h2 := lo_le_one; have h3 := lo_pos; have hu := u_pos
  have : lo * (u / 2 ^ 19) ≤ u / 2 ^ 19 := by
    have := mul_le_mul_of_nonneg_right h2 (by positivity : (0 : ℚ) ≤ u / 2 ^ 19); linarith
  linarith only [h1, this]

set_option exponentiation.threshold 1100 in
theorem eta_big : eta * 2 ^ 1003 = u / 2 ^ 18 := by unfold eta; rw [u_val']; norm_num

set_option exponentiation.threshold 2100 in
theorem hi_lo : 2 * hi ≤ 2 ^ 2004 * lo := by unfold hi lo; norm_num

set_option exponentiation.threshold 2100 in
/-- d / l at most 2^1003 when d² ≤ 2 A Q, A ≤ hi and l ≥ Q / 2 ≥ lo / 2. -/
theorem ratio_le {d l A Q : ℚ} (_hd : 0 < d) (hA : A ≤ hi) (hQ : lo ≤ Q) (hl : Q / 2 ≤ l)
    (hd2 : d ^ 2 ≤ 2 * (A * Q)) : d / l ≤ 2 ^ 1003 := by
  have hQ0 : 0 < Q := lt_of_lt_of_le lo_pos hQ
  have hl0 : 0 < l := by linarith
  rw [div_le_iff₀ hl0]
  by_contra hc
  push Not at hc
  have a : 2 ^ 1002 * Q ≤ 2 ^ 1003 * l := by
    have := mul_le_mul_of_nonneg_left hl (by positivity : (0 : ℚ) ≤ 2 ^ 1003)
    have e : (2 : ℚ) ^ 1003 * (Q / 2) = 2 ^ 1002 * Q := by norm_num; ring
    linarith
  have b : (2 ^ 1002 * Q) ^ 2 < d ^ 2 := pow_lt_pow_left₀ (by linarith) (by positivity) (by norm_num)
  have c : 2 * (A * Q) ≤ 2 * hi * Q := by nlinarith
  have d' : 2 * hi * Q ≤ 2 ^ 2004 * lo * Q := mul_le_mul_of_nonneg_right hi_lo hQ0.le
  have e' : 2 ^ 2004 * lo * Q ≤ (2 ^ 1002 * Q) ^ 2 := by
    have e : ((2 : ℚ) ^ 1002 * Q) ^ 2 = 2 ^ 2004 * Q * Q := by
      rw [mul_pow, ← pow_mul]; ring
    rw [e]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hQ (by positivity)) hQ0.le
  linarith

/-- A product of two numbers from below. -/
theorem prod_lb {p q A B a b : ℚ} (pa : A - a ≤ p) (qb : B - b ≤ q) (pn : 0 ≤ p) (qn : 0 ≤ q)
    (A0 : 0 ≤ A) (B0 : 0 ≤ B) (a0 : 0 ≤ a) (b0 : 0 ≤ b) : A * B - a * B - b * A ≤ p * q := by
  rcases le_total a A with ha | ha
  · rcases le_total b B with hb | hb
    · have := mul_le_mul pa qb (by linarith) pn
      nlinarith [mul_nonneg a0 b0]
    · nlinarith [mul_nonneg pn qn, mul_nonneg A0 (sub_nonneg.mpr hb)]
  · nlinarith [mul_nonneg pn qn, mul_nonneg B0 (sub_nonneg.mpr ha)]

set_option exponentiation.threshold 1100 in
/-- k from below: k ≥ d² / (l0 l2) (1 - u)³ - u / 2^17. -/
theorem k_ge {l0 l2 d : ℚ} (h0 : 0 < l0) (h2 : 0 < l2) (hd : 0 < d) (b0 : d / l0 ≤ 2 ^ 1003)
    (b2 : d / l2 ≤ 2 ^ 1003) :
    d ^ 2 / (l0 * l2) * (1 - u) ^ 3 - u / 2 ^ 17 ≤ R.rnd (R.rnd (d / l2) * R.rnd (d / l0)) := by
  have hu := u_pos
  have u1 : (0 : ℚ) ≤ 1 - u := by unfold u; norm_num
  have v0 : 0 < d / l0 := by positivity
  have v2 : 0 < d / l2 := by positivity
  have p2 := rnd_ge R (d / l2)
  have p0 := rnd_ge R (d / l0)
  rw [abs_of_pos v2] at p2
  rw [abs_of_pos v0] at p0
  set p := R.rnd (d / l2)
  set q := R.rnd (d / l0)
  have pn : 0 ≤ p := R.rnd_nonneg v2.le
  have qn : 0 ≤ q := R.rnd_nonneg v0.le
  have e0 := eta_nn
  set A := d / l2 * (1 - u) with hA
  set B := d / l0 * (1 - u) with hB
  have A0 : 0 ≤ A := by positivity
  have B0 : 0 ≤ B := by positivity
  have pa : A - eta / 2 ≤ p := by
    have e : A = d / l2 - u * (d / l2) := by rw [hA]; ring
    linarith
  have qb : B - eta / 2 ≤ q := by
    have e : B = d / l0 - u * (d / l0) := by rw [hB]; ring
    linarith
  have pq := prod_lb pa qb pn qn A0 B0 (by positivity) (by positivity)
  have pqn : 0 ≤ p * q := mul_nonneg pn qn
  have k := rnd_ge R (p * q)
  rw [abs_of_nonneg pqn] at k
  have Ab : A ≤ 2 ^ 1003 := by
    have e : A = d / l2 - u * (d / l2) := by rw [hA]; ring
    have : 0 ≤ u * (d / l2) := by positivity
    linarith
  have Bb : B ≤ 2 ^ 1003 := by
    have e : B = d / l0 - u * (d / l0) := by rw [hB]; ring
    have : 0 ≤ u * (d / l0) := by positivity
    linarith
  have t1 : eta / 2 * B ≤ eta / 2 * 2 ^ 1003 := mul_le_mul_of_nonneg_left Bb (by positivity)
  have t2 : eta / 2 * A ≤ eta / 2 * 2 ^ 1003 := mul_le_mul_of_nonneg_left Ab (by positivity)
  have eb := eta_big
  have e : A * B = d ^ 2 / (l0 * l2) * (1 - u) ^ 2 := by rw [hA, hB]; field_simp
  rw [e] at pq
  -- k ≥ pq (1 - u) - eta / 2 ≥ (d²/(l0 l2) (1-u)² - u/2^18) (1 - u) - eta / 2.
  have k' : p * q * (1 - u) - eta / 2 ≤ R.rnd (p * q) := by
    have e : p * q * (1 - u) = p * q - u * (p * q) := by ring
    linarith
  have m := mul_le_mul_of_nonneg_right pq u1
  have eu : eta ≤ u / 2 ^ 19 := eta_u
  have m2 : (d ^ 2 / (l0 * l2) * (1 - u) ^ 2 - eta / 2 * 2 ^ 1003 - eta / 2 * 2 ^ 1003) * (1 - u)
      ≤ (d ^ 2 / (l0 * l2) * (1 - u) ^ 2 - eta / 2 * B - eta / 2 * A) * (1 - u) :=
    mul_le_mul_of_nonneg_right (by linarith) u1
  have e2 : (d ^ 2 / (l0 * l2) * (1 - u) ^ 2 - eta / 2 * 2 ^ 1003 - eta / 2 * 2 ^ 1003) * (1 - u)
      = d ^ 2 / (l0 * l2) * (1 - u) ^ 3 - eta * 2 ^ 1003 * (1 - u) := by ring
  rw [e2, eb] at m2
  have t3 : u / 2 ^ 18 * (1 - u) ≤ u / 2 ^ 18 := by nlinarith
  have t4 : u / 2 ^ 18 + eta / 2 ≤ u / 2 ^ 17 := by linarith only [eu, hu]
  linarith only [t3, t4, m2, m, k', k]

/-- Facts of the circumcircle branch at a, the triangle acute. -/
structure Acute (C : Corner R) : Prop where
  hx : 0 < C.x
  hy : 0 < C.y
  hz : 0 < C.z
  h0 : C.l0 ≤ C.l1
  h2 : C.l2 ≤ C.l1
  hd : 0 < C.da

/-- The longest computed side's corner has cos² at most (1 + 39u) / 4. -/
theorem Acute.cos {C : Corner R} (A : Acute R C) :
    4 * C.x ^ 2 ≤ (1 + 39 * u) * ((C.x + C.y) * (C.z + C.x)) := by
  have hu := u_pos
  have he := epsL_small
  have e13 : ∀ {L M l m : ℚ}, 0 ≤ L → 0 ≤ M → (1 - epsL) * L ≤ l → m ≤ (1 + epsL) * M → l ≤ m →
      L ≤ (1 + 13 * u) * M := by
    intro L M l m hL hM a b c
    have : (1 - epsL) * L ≤ (1 + epsL) * M := by linarith
    have k : (1 + epsL) ≤ (1 + 13 * u) * (1 - epsL) := by rw [epsL_val, u_val']; norm_num
    nlinarith
  have q0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have q1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have q2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  have a0 := e13 q0 q1 C.lb0 C.ub1 A.h0
  have a2 := e13 q2 q1 C.lb2 C.ub1 A.h2
  have := cos_quarter A.hx A.hy A.hz (e := 13 * u) (by positivity) (by unfold u; norm_num) a0 a2
  linarith

/-- m from above when it is not clamped: m |ab|² |ca|² ≤ G (1 + 15u). -/
theorem Acute.mm {C : Corner R} (A : Acute R C)
    (hm : 1 / 2 < R.rnd (1 - R.rnd (R.rnd (C.da / C.l2) * R.rnd (C.da / C.l0)))) :
    R.rnd (1 - R.rnd (R.rnd (C.da / C.l2) * R.rnd (C.da / C.l0))) * ((C.x + C.y) * (C.z + C.x))
      ≤ ((C.x + C.y) * (C.z + C.x) - C.x ^ 2) * (1 + 15 * u) := by
  have hu := u_pos
  have he := epsL_small
  have he0 : 0 ≤ epsL := by unfold epsL; positivity
  set P := (C.x + C.y) * (C.z + C.x) with hP
  set X2 := C.x ^ 2 with hX2
  have q0 : 0 < C.x + C.y := lt_of_lt_of_le lo_pos C.lo0
  have q2 : 0 < C.z + C.x := lt_of_lt_of_le lo_pos C.lo2
  have hP0 : 0 < P := mul_pos q0 q2
  have cq := A.cos
  rw [← hP, ← hX2] at cq
  -- |da - x| x ≤ epsL (1 + 39u) / 2 P.
  have ea := C.ea
  rw [← hP] at ea
  set t := C.da - C.x with ht
  have tx : |t| * C.x ≤ epsL * (1 + 39 * u) / 2 * P := by
    have s1 : (|t| * C.x) ^ 2 ≤ (epsL * (1 + 39 * u) / 2 * P) ^ 2 := by
      rw [mul_pow, sq_abs]
      have : C.x ^ 2 ≤ (1 + 39 * u) / 4 * P := by linarith
      have h1 := mul_le_mul ea this (by positivity) (by positivity)
      have h2 : epsL ^ 2 * P * ((1 + 39 * u) / 4 * P) ≤ (epsL * (1 + 39 * u) / 2 * P) ^ 2 := by
        have : (1 + 39 * u) / 4 ≤ ((1 + 39 * u) / 2) ^ 2 := by nlinarith
        have := mul_le_mul_of_nonneg_left this (by positivity : 0 ≤ epsL ^ 2 * P * P)
        nlinarith
      linarith
    exact (pow_le_pow_iff_left₀ (by have := A.hx; positivity) (by positivity) (by norm_num)).mp s1
  have dsq : X2 - epsL * (1 + 39 * u) * P ≤ C.da ^ 2 := by
    have e : C.da ^ 2 = X2 + 2 * C.x * t + t ^ 2 := by rw [hX2, ht]; ring
    have : -(|t| * C.x) ≤ t * C.x := by
      have := neg_abs_le t
      nlinarith [A.hx]
    nlinarith [sq_nonneg t]
  -- l0 l2 within (1 + epsL)² P.
  have l0p : 0 < C.l0 := by have := C.lb0; nlinarith
  have l2p : 0 < C.l2 := by have := C.lb2; nlinarith
  have ll : C.l0 * C.l2 ≤ (1 + epsL) ^ 2 * P := by
    have := mul_le_mul C.ub0 C.ub2 l2p.le (by positivity)
    rw [hP]; nlinarith
  -- d² / (l0 l2) P ≥ (X2 - epsL (1 + 39u) P) / (1 + epsL)².
  have rq : (X2 - epsL * (1 + 39 * u) * P) / (1 + epsL) ^ 2 ≤ C.da ^ 2 / (C.l0 * C.l2) * P := by
    rcases le_total (X2 - epsL * (1 + 39 * u) * P) 0 with hn | hn
    · have : (X2 - epsL * (1 + 39 * u) * P) / (1 + epsL) ^ 2 ≤ 0 :=
        div_nonpos_of_nonpos_of_nonneg hn (by positivity)
      have : 0 ≤ C.da ^ 2 / (C.l0 * C.l2) * P := by positivity
      linarith
    · rw [div_le_iff₀ (by positivity), div_mul_eq_mul_div, div_mul_eq_mul_div,
        le_div_iff₀ (by positivity)]
      have := mul_le_mul dsq ll (by positivity) (by positivity)
      nlinarith
  -- The ratios are at most 2^1003.
  have d2 : C.da ^ 2 ≤ 2 * P := by
    have e : C.da ^ 2 = X2 + 2 * C.x * t + t ^ 2 := by rw [hX2, ht]; ring
    have : 2 * C.x * t ≤ X2 + t ^ 2 := by rw [hX2]; nlinarith [sq_nonneg (C.x - t)]
    have t2 : t ^ 2 ≤ P / 1000 := by
      have : epsL ^ 2 ≤ 1 / 1000 := by nlinarith
      have := mul_le_mul_of_nonneg_right this hP0.le
      linarith
    have x2 : X2 ≤ P / 2 := by unfold u at cq; linarith
    linarith
  have b0 : C.da / C.l0 ≤ 2 ^ 1003 := by
    apply ratio_le A.hd C.hi2 C.lo0 (by have := C.lb0; nlinarith)
    rw [hP] at d2; linarith [mul_comm (C.x + C.y) (C.z + C.x)]
  have b2 : C.da / C.l2 ≤ 2 ^ 1003 := by
    apply ratio_le A.hd C.hi0 C.lo2 (by have := C.lb2; nlinarith)
    rw [hP] at d2; linarith
  have kg := k_ge R l0p l2p A.hd b0 b2
  set k := R.rnd (R.rnd (C.da / C.l2) * R.rnd (C.da / C.l0))
  -- 1 - k ≥ 0, else m ≤ 0.
  have k1 : 0 ≤ 1 - k := by
    by_contra hc; push Not at hc
    have := R.mono hc.le
    rw [Rounding.rnd_zero] at this
    linarith
  have mu := rnd_le R (1 - k)
  rw [abs_of_nonneg k1] at mu
  have eu := eta_u
  -- Multiply through by P and finish numerically.
  have kP : (C.da ^ 2 / (C.l0 * C.l2) * (1 - u) ^ 3 - u / 2 ^ 17) * P ≤ k * P :=
    mul_le_mul_of_nonneg_right kg hP0.le
  have rq3 := mul_le_mul_of_nonneg_right rq (by unfold u; norm_num : (0 : ℚ) ≤ (1 - u) ^ 3)
  have mP := mul_le_mul_of_nonneg_right mu hP0.le
  have eP := mul_le_mul_of_nonneg_right eu hP0.le
  set W := C.da ^ 2 / (C.l0 * C.l2) * P
  have e1 : (C.da ^ 2 / (C.l0 * C.l2) * (1 - u) ^ 3 - u / 2 ^ 17) * P = W * (1 - u) ^ 3 - u / 2 ^ 17 * P := by
    ring
  rw [e1] at kP
  have e2 : (1 - k + u * (1 - k) + eta / 2) * P = P - k * P + u * P - u * (k * P) + eta * P / 2 := by ring
  rw [e2] at mP
  have kP0 : 0 ≤ k * P := mul_nonneg (k_nonneg R l2p l0p A.hd) hP0.le
  have ukP : u * (W * (1 - u) ^ 3 - u / 2 ^ 17 * P) ≤ u * (k * P) := mul_le_mul_of_nonneg_left kP hu.le
  rw [epsL_val, u_val'] at rq3
  rw [u_val'] at kP mP eP cq ukP ⊢
  ring_nf at rq3 kP mP eP cq ukP ⊢
  linarith only [rq3, kP, mP, eP, cq, ukP, hP0, sq_nonneg C.x]

/-- Circum, sound when the triangle is acute. -/
theorem circ_sound_acute (C : Corner R) (A : Acute R C) :
    ofDots C.x C.y C.z ≤ (1 - u) ^ 2 * circVal R C.l1 C.l2 C.l0 C.da := by
  have hu := u_pos
  have he := epsL_small
  have he0 : 0 ≤ epsL := by unfold epsL; positivity
  have q0 : 0 < C.x + C.y := lt_of_lt_of_le lo_pos C.lo0
  have q1 : 0 < C.y + C.z := lt_of_lt_of_le lo_pos C.lo1
  have q2 : 0 < C.z + C.x := lt_of_lt_of_le lo_pos C.lo2
  have l1p : 0 ≤ C.l1 := by have := C.lb1; nlinarith
  have K : (0 : ℚ) ≤ acuteWide * (1 - u) ^ 4 * (1 - u / 1024) := by
    unfold acuteWide; rw [u_val']; norm_num
  by_cases hc : R.rnd (1 - R.rnd (R.rnd (C.da / C.l2) * R.rnd (C.da / C.l0))) ≤ 1 / 2
  · -- Clamped: m = 1/2, and E ≤ the longest side's square / 6.
    have hm : circM R C.l2 C.l0 C.da ≤ 1 / 2 := max_le hc (le_refl _)
    have fin := circ_final R C (by norm_num) (by norm_num) hm
    refine le_trans ?_ fin
    have M0 : C.x + C.y ≤ C.l1 / (1 - epsL) := by
      rw [le_div_iff₀ (by linarith)]; nlinarith [C.lb0, A.h0]
    have M1 : C.y + C.z ≤ C.l1 / (1 - epsL) := by
      rw [le_div_iff₀ (by linarith)]; nlinarith [C.lb1]
    have M2 : C.z + C.x ≤ C.l1 / (1 - epsL) := by
      rw [le_div_iff₀ (by linarith)]; nlinarith [C.lb2, A.h2]
    have six := ofDots_le_sixth A.hx A.hy A.hz M0 M1 M2
    refine le_trans six ?_
    rw [div_div, div_le_div_iff₀ (by nlinarith) (by norm_num)]
    have num : 6 * (1 - epsL) * (acuteWide * (1 - u) ^ 4 * (1 - u / 1024)) ≥ 8 * (1 / 2) := by
      unfold acuteWide; rw [epsL_val, u_val']; norm_num
    nlinarith [mul_le_mul_of_nonneg_left num l1p]
  · push Not at hc
    have mm := Acute.mm R A hc
    set P := (C.x + C.y) * (C.z + C.x) with hP
    set G := P - C.x ^ 2 with hG
    have hP0 : 0 < P := mul_pos q0 q2
    have cq := A.cos
    rw [← hP] at cq
    have hG0 : 0 < G := by
      rw [hG]; unfold u at cq; nlinarith
    set B := G / P * (1 + 15 * u) with hB
    have hmB : circM R C.l2 C.l0 C.da ≤ B := by
      unfold circM
      apply max_le
      · rw [hB, div_mul_eq_mul_div, le_div_iff₀ hP0]; linarith
      · rw [hB, div_mul_eq_mul_div, le_div_iff₀ hP0]; unfold u at cq ⊢; nlinarith
    have hB1 : 1 / 2 ≤ B := by
      rw [hB, div_mul_eq_mul_div, le_div_iff₀ hP0]; unfold u at cq ⊢; nlinarith
    have hB2 : B ≤ 2 := by
      rw [hB, div_mul_eq_mul_div, div_le_iff₀ hP0]; unfold u; nlinarith [sq_nonneg C.x]
    have fin := circ_final R C hB1 hB2 hmB
    refine le_trans ?_ fin
    -- E = P |bc|² / (8 G).
    have eq := ofDots_acute_eq A.hx A.hy A.hz
    rw [← hP, ← hG] at eq
    have hE : ofDots C.x C.y C.z = P * (C.y + C.z) / (8 * G) := by
      field_simp; rw [mul_comm] at eq; linarith [eq]
    rw [hE, hB, le_div_iff₀ (by positivity)]
    have e : C.l1 * acuteWide * (1 - u) ^ 4 * (1 - u / 1024)
        = C.l1 * (acuteWide * (1 - u) ^ 4 * (1 - u / 1024)) := by ring
    rw [e]
    have num : (1 + 15 * u) ≤ (1 - epsL) * (acuteWide * (1 - u) ^ 4 * (1 - u / 1024)) := by
      unfold acuteWide; rw [epsL_val, u_val']; norm_num
    have lb := C.lb1
    have f : (C.y + C.z) * (1 + 15 * u) ≤ C.l1 * (acuteWide * (1 - u) ^ 4 * (1 - u / 1024)) := by
      nlinarith [mul_le_mul_of_nonneg_left num q1.le]
    have g := mul_le_mul_of_nonneg_left f (by positivity : 0 ≤ P / (8 * G) * (8 * G))
    field_simp
    field_simp at g
    nlinarith [g]

/-- Circum, sound. -/
theorem circ_sound (C : Corner R) (h0 : C.l0 ≤ C.l1) (h2 : C.l2 ≤ C.l1) (hd : 0 < C.da) :
    ofDots C.x C.y C.z ≤ (1 - u) ^ 2 * circVal R C.l1 C.l2 C.l0 C.da := by
  by_cases hn : C.x ≤ 0 ∨ C.y ≤ 0 ∨ C.z ≤ 0
  · exact circ_sound_obtuse R C h0 h2 hd hn
  · push Not at hn
    exact circ_sound_acute R C ⟨hn.1, hn.2.1, hn.2.2, h0, h2, hd⟩

/-- A computed square at most another's: L ≤ (1 + 13u) M. -/
theorem le_13 {L M l m : ℚ} (_hL : 0 ≤ L) (hM : 0 ≤ M) (a : (1 - epsL) * L ≤ l)
    (b : m ≤ (1 + epsL) * M) (c : l ≤ m) : L ≤ (1 + 13 * u) * M := by
  have he := epsL_small
  have : (1 - epsL) * L ≤ (1 + epsL) * M := by linarith
  have k : (1 + epsL) ≤ (1 + 13 * u) * (1 - epsL) := by rw [epsL_val, u_val']; norm_num
  nlinarith

/-- A short side A beside a dot within e of D: (A + |D| + |t|)² ≤ 14u P. -/
theorem short_sq {A Y T P : ℚ} (_hA : 0 ≤ A) (hP : 0 ≤ P) (hA2 : A ^ 2 ≤ 13 * u * P)
    (hY : Y ^ 2 ≤ epsL ^ 2 * P) (hT : T ^ 2 ≤ epsL ^ 2 * P) :
    (A + (|Y| + |T|)) ^ 2 ≤ 14 * u * P := by
  have sp := sq_split (A := A) (B := |Y| + |T|) (θ := 1 / 64) (by norm_num)
  have b : (|Y| + |T|) ^ 2 ≤ 4 * epsL ^ 2 * P := by
    have : (|Y| + |T|) ^ 2 ≤ 2 * |Y| ^ 2 + 2 * |T| ^ 2 := by nlinarith [sq_nonneg (|Y| - |T|)]
    rw [sq_abs, sq_abs] at this
    linarith
  have c : (1 + 1 / 64) * (13 * u) + (1 + 1 / (1 / 64)) * (4 * epsL ^ 2) ≤ 14 * u := by
    rw [epsL_val, u_val']; norm_num
  have d := mul_le_mul_of_nonneg_right c hP
  nlinarith [mul_le_mul_of_nonneg_left hA2 (by norm_num : (0 : ℚ) ≤ 1 + 1 / 64),
    mul_le_mul_of_nonneg_left b (by norm_num : (0 : ℚ) ≤ 1 + 1 / (1 / 64))]

/-- In a right or obtuse triangle whose computed dots are all above 0, the
dot at the longest computed side's corner is small: da² ≤ 14u |ab|² |ca|². -/
theorem obtuse_small (C : Corner R) (h0 : C.l0 ≤ C.l1) (h2 : C.l2 ≤ C.l1) (hd : 0 < C.da)
    (hdb : 0 < C.db) (hdc : 0 < C.dc) (hn : C.x ≤ 0 ∨ C.y ≤ 0 ∨ C.z ≤ 0) :
    C.da ^ 2 ≤ 14 * u * ((C.x + C.y) * (C.z + C.x)) := by
  have hu := u_pos
  have he := epsL_small
  have q0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have q1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have q2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  have hP : 0 ≤ (C.x + C.y) * (C.z + C.x) := mul_nonneg q0 q2
  set t := C.da - C.x with ht
  have ea : t ^ 2 ≤ epsL ^ 2 * ((C.x + C.y) * (C.z + C.x)) := C.ea
  rcases le_or_gt C.x 0 with hx | hx
  · have : C.da ≤ t := by rw [ht]; linarith
    have : C.da ^ 2 ≤ t ^ 2 := pow_le_pow_left₀ hd.le this 2
    have : epsL ^ 2 ≤ 14 * u := by rw [epsL_val, u_val']; norm_num
    nlinarith
  have hda : C.da ≤ C.x + |t| := by have := le_abs_self t; linarith
  rcases hn with hn | hn | hn
  · linarith
  · -- Obtuse at b.
    have s : C.y ^ 2 ≤ epsL ^ 2 * ((C.x + C.y) * (C.z + C.x)) := by
      have y2 : C.y ^ 2 ≤ (C.db - C.y) ^ 2 := by nlinarith
      have L12 : (C.y + C.z) ≤ (C.z + C.x) := by linarith
      have := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right L12 q0) (sq_nonneg epsL)
      nlinarith [C.eb]
    have a := le_13 q2 q1 C.lb2 C.ub1 h2
    have A1 : C.x + C.y ≤ 13 * u * (C.z + C.x) := by nlinarith
    have A2 : (C.x + C.y) ^ 2 ≤ 13 * u * ((C.x + C.y) * (C.z + C.x)) := by nlinarith
    have k := short_sq q0 hP A2 s ea
    have e : C.x = (C.x + C.y) + |C.y| := by rw [abs_of_nonpos hn]; ring
    have : C.da ≤ (C.x + C.y) + (|C.y| + |t|) := by linarith
    have := pow_le_pow_left₀ hd.le this 2
    linarith
  · -- Obtuse at c.
    have s : C.z ^ 2 ≤ epsL ^ 2 * ((C.x + C.y) * (C.z + C.x)) := by
      have z2 : C.z ^ 2 ≤ (C.dc - C.z) ^ 2 := by nlinarith
      have L10 : (C.y + C.z) ≤ (C.x + C.y) := by linarith
      have := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left L10 q2) (sq_nonneg epsL)
      nlinarith [C.ec]
    have a := le_13 q0 q1 C.lb0 C.ub1 h0
    have A1 : C.z + C.x ≤ 13 * u * (C.x + C.y) := by nlinarith
    have A2 : (C.z + C.x) ^ 2 ≤ 13 * u * ((C.x + C.y) * (C.z + C.x)) := by nlinarith
    have k := short_sq q2 hP A2 s ea
    have e : C.x = (C.z + C.x) + |C.z| := by rw [abs_of_nonpos hn]; ring
    have : C.da ≤ (C.z + C.x) + (|C.z| + |t|) := by linarith
    have := pow_le_pow_left₀ hd.le this 2
    linarith

set_option exponentiation.threshold 1100 in
/-- k from above: k ≤ d² / (l0 l2) (1 + u)³ + u / 2^17. -/
theorem k_le {l0 l2 d : ℚ} (h0 : 0 < l0) (h2 : 0 < l2) (hd : 0 < d) (b0 : d / l0 ≤ 2 ^ 1003)
    (b2 : d / l2 ≤ 2 ^ 1003) :
    R.rnd (R.rnd (d / l2) * R.rnd (d / l0)) ≤ d ^ 2 / (l0 * l2) * (1 + u) ^ 3 + u / 2 ^ 17 := by
  have hu := u_pos
  have v0 : 0 < d / l0 := by positivity
  have v2 : 0 < d / l2 := by positivity
  have p2 := rnd_le R (d / l2)
  have p0 := rnd_le R (d / l0)
  rw [abs_of_pos v2] at p2
  rw [abs_of_pos v0] at p0
  set p := R.rnd (d / l2)
  set q := R.rnd (d / l0)
  have pn : 0 ≤ p := R.rnd_nonneg v2.le
  have qn : 0 ≤ q := R.rnd_nonneg v0.le
  have e0 := eta_nn
  have pa : p ≤ d / l2 * (1 + u) + eta / 2 := by linarith
  have qb : q ≤ d / l0 * (1 + u) + eta / 2 := by linarith
  have pq := mul_le_mul pa qb qn (by positivity)
  have k := rnd_le R (p * q)
  rw [abs_of_nonneg (mul_nonneg pn qn)] at k
  have e : (d / l2 * (1 + u) + eta / 2) * (d / l0 * (1 + u) + eta / 2)
      = d ^ 2 / (l0 * l2) * (1 + u) ^ 2 + eta / 2 * (1 + u) * (d / l2) + eta / 2 * (1 + u) * (d / l0)
        + eta ^ 2 / 4 := by field_simp; ring
  rw [e] at pq
  have t1 : eta / 2 * (1 + u) * (d / l2) ≤ eta / 2 * (1 + u) * 2 ^ 1003 :=
    mul_le_mul_of_nonneg_left b2 (by positivity)
  have t2 : eta / 2 * (1 + u) * (d / l0) ≤ eta / 2 * (1 + u) * 2 ^ 1003 :=
    mul_le_mul_of_nonneg_left b0 (by positivity)
  have eb := eta_big
  have eu := eta_u
  have esq : eta ^ 2 ≤ eta * (u / 2 ^ 60) := eta_sq
  have q1 : p * q ≤ d ^ 2 / (l0 * l2) * (1 + u) ^ 2 + (1 + u) * (u / 2 ^ 18) + eta ^ 2 / 4 := by
    have : eta / 2 * (1 + u) * 2 ^ 1003 + eta / 2 * (1 + u) * 2 ^ 1003 = (1 + u) * (eta * 2 ^ 1003) := by
      ring
    rw [eb] at this
    linarith
  have q2 := mul_le_mul_of_nonneg_right q1 (by positivity : (0 : ℚ) ≤ 1 + u)
  have e2 : (d ^ 2 / (l0 * l2) * (1 + u) ^ 2 + (1 + u) * (u / 2 ^ 18) + eta ^ 2 / 4) * (1 + u)
      = d ^ 2 / (l0 * l2) * (1 + u) ^ 3 + (1 + u) ^ 2 * (u / 2 ^ 18) + eta ^ 2 / 4 * (1 + u) := by ring
  rw [e2] at q2
  have kk : R.rnd (p * q) ≤ p * q * (1 + u) + eta / 2 := by linarith
  have small : (1 + u) ^ 2 * (u / 2 ^ 18) + eta ^ 2 / 4 * (1 + u) + eta / 2 ≤ u / 2 ^ 17 := by
    rw [u_val'] at eu esq ⊢
    ring_nf at eu esq ⊢
    nlinarith
  linarith

/-- CIRCUM after the slack, from below on m: Bm ≤ m. -/
theorem circ_final_up (C : Corner R) {x y d Bm : ℚ} (hB : 1 / 2 ≤ Bm) (hB2 : Bm ≤ 2)
    (hm : Bm ≤ circM R x y d) :
    (1 + u) ^ 2 * circVal R C.l1 x y d ≤ C.l1 * acuteWide * (1 + u) ^ 6 / (8 * Bm) := by
  have hu := u_pos
  have e0 := eta_nn
  have el := eta_rel C.lo1
  have lb := C.lb1
  have he := epsL_small
  have q1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have l1n : 0 ≤ C.l1 := by nlinarith
  rw [circVal_eq]
  set m := circM R x y d
  have mpos : 0 < m := by linarith
  set h := R.rnd (C.l1 * (1 / 8)) with hh
  have hh' := eighth_le R C.l1 C.v1
  have hnn : 0 ≤ h := R.rnd_nonneg (by positivity)
  have hm' : h / m ≤ (C.l1 / 8 + eta / 2) / Bm := by
    rw [div_le_div_iff₀ mpos (by linarith)]
    nlinarith [mul_le_mul hh' hm (by linarith) (by positivity)]
  set g := R.rnd (h / m)
  have hg := rnd_le R (h / m)
  rw [abs_of_nonneg (div_nonneg hnn mpos.le)] at hg
  have gnn : 0 ≤ g := R.rnd_nonneg (div_nonneg hnn mpos.le)
  have gw : 0 ≤ g * acuteWide := by unfold acuteWide; positivity
  have hz := rnd_le R (g * acuteWide)
  rw [abs_of_nonneg gw] at hz
  set zz := R.rnd (g * acuteWide)
  have znn : 0 ≤ zz := R.rnd_nonneg gw
  have sn : 0 ≤ zz + slack := by unfold slack; positivity
  have hf := rnd_le R (zz + slack)
  rw [abs_of_nonneg sn] at hf
  set X := (C.l1 / 8 + eta / 2) / Bm with hX
  have X0 : 0 ≤ X := by positivity
  have a : g ≤ X * (1 + u) + eta / 2 := by
    have := mul_le_mul_of_nonneg_right hm' (by positivity : (0 : ℚ) ≤ 1 + u)
    linarith
  have b : zz ≤ (X * (1 + u) + eta / 2) * acuteWide * (1 + u) + eta / 2 := by
    have := mul_le_mul_of_nonneg_right a (by unfold acuteWide; positivity : (0 : ℚ) ≤ acuteWide)
    have := mul_le_mul_of_nonneg_right this (by positivity : (0 : ℚ) ≤ 1 + u)
    linarith
  have c : R.rnd (zz + slack) ≤
      (((X * (1 + u) + eta / 2) * acuteWide * (1 + u) + eta / 2) + slack) * (1 + u) + eta / 2 := by
    have := mul_le_mul_of_nonneg_right (add_le_add_right b slack) (by positivity : (0 : ℚ) ≤ 1 + u)
    linarith
  refine le_trans (mul_le_mul_of_nonneg_left c (sq_nonneg _)) ?_
  -- eta ≤ X u / 2^14: X ≥ l1 / 16, l1 ≥ |bc|² / 2.
  have el2 : eta ≤ X * (u / 2 ^ 13) := by
    have : C.y + C.z ≤ 2 * C.l1 := by nlinarith
    have e1 : eta ≤ 2 * C.l1 * (u / 2 ^ 19) := by
      have := mul_le_mul_of_nonneg_right this (by positivity : (0 : ℚ) ≤ u / 2 ^ 19)
      linarith
    have : C.l1 / 8 / 2 ≤ X := by
      rw [hX, div_le_div_iff₀ (by norm_num) (by linarith)]; nlinarith
    rw [u_val'] at e1 ⊢
    ring_nf at e1 this ⊢
    linarith
  have hl1 : C.l1 = 8 * (X * Bm - eta / 2) := by
    rw [hX, div_mul_cancel₀ _ (by linarith)]; ring
  rw [hl1, show 8 * (X * Bm - eta / 2) * acuteWide * (1 + u) ^ 6 / (8 * Bm)
      = (X - eta / (2 * Bm)) * acuteWide * (1 + u) ^ 6 by field_simp]
  have eB : eta / (2 * Bm) ≤ eta := by
    rw [div_le_iff₀ (by linarith)]; nlinarith
  unfold acuteWide slack
  rw [u_val'] at el2 ⊢
  have eB' := mul_le_mul_of_nonneg_right eB
    (by norm_num : (0 : ℚ) ≤ (1 + 32 * (1 / 9007199254740992)) * (1 + 1 / 9007199254740992) ^ 6)
  ring_nf at el2 eB' ⊢
  nlinarith

/-- In the acute branch, da² ≤ x² + epsL (1 + 39u) P + epsL² P. -/
theorem Acute.dsq {C : Corner R} (A : Acute R C) :
    C.da ^ 2 ≤ C.x ^ 2 + epsL * (1 + 39 * u) * ((C.x + C.y) * (C.z + C.x))
      + epsL ^ 2 * ((C.x + C.y) * (C.z + C.x)) := by
  have hu := u_pos
  have he0 : 0 ≤ epsL := by unfold epsL; positivity
  set P := (C.x + C.y) * (C.z + C.x) with hP
  have q0 : 0 < C.x + C.y := lt_of_lt_of_le lo_pos C.lo0
  have q2 : 0 < C.z + C.x := lt_of_lt_of_le lo_pos C.lo2
  have hP0 : 0 < P := mul_pos q0 q2
  have cq := A.cos
  rw [← hP] at cq
  have ea := C.ea
  rw [← hP] at ea
  set t := C.da - C.x with ht
  have tx : |t| * C.x ≤ epsL * (1 + 39 * u) / 2 * P := by
    have s1 : (|t| * C.x) ^ 2 ≤ (epsL * (1 + 39 * u) / 2 * P) ^ 2 := by
      rw [mul_pow, sq_abs]
      have : C.x ^ 2 ≤ (1 + 39 * u) / 4 * P := by linarith
      have h1 := mul_le_mul ea this (by positivity) (by positivity)
      have h2 : epsL ^ 2 * P * ((1 + 39 * u) / 4 * P) ≤ (epsL * (1 + 39 * u) / 2 * P) ^ 2 := by
        have : (1 + 39 * u) / 4 ≤ ((1 + 39 * u) / 2) ^ 2 := by nlinarith
        have := mul_le_mul_of_nonneg_left this (by positivity : 0 ≤ epsL ^ 2 * P * P)
        nlinarith
      linarith
    exact (pow_le_pow_iff_left₀ (by have := A.hx; positivity) (by positivity) (by norm_num)).mp s1
  have e : C.da ^ 2 = C.x ^ 2 + 2 * C.x * t + t ^ 2 := by rw [ht]; ring
  have : t * C.x ≤ |t| * C.x := mul_le_mul_of_nonneg_right (le_abs_self t) A.hx.le
  nlinarith

theorem w6_nonneg : 0 ≤ acuteWide * (1 + u) ^ 6 := by
  unfold acuteWide; have := u_pos; positivity

theorem num_tight15 : acuteWide * (1 + u) ^ 6 * (1 + epsL) ≤ (1 - 15 * u) * (1 + 1 / 2 ^ 47) := by
  unfold acuteWide; rw [epsL_val, u_val']; norm_num

set_option maxHeartbeats 1000000 in
/-- Circum, tight: every computed dot above 0. -/
theorem circ_tight (C : Corner R) (h0 : C.l0 ≤ C.l1) (h2 : C.l2 ≤ C.l1) (hd : 0 < C.da)
    (hdb : 0 < C.db) (hdc : 0 < C.dc) :
    (1 + u) ^ 2 * circVal R C.l1 C.l2 C.l0 C.da ≤ ofDots C.x C.y C.z * (1 + 1 / 2 ^ 47) := by
  have hu := u_pos
  have he := epsL_small
  have he0 : 0 ≤ epsL := by unfold epsL; positivity
  have q0 : 0 < C.x + C.y := lt_of_lt_of_le lo_pos C.lo0
  have q1 : 0 < C.y + C.z := lt_of_lt_of_le lo_pos C.lo1
  have q2 : 0 < C.z + C.x := lt_of_lt_of_le lo_pos C.lo2
  set P := (C.x + C.y) * (C.z + C.x) with hP
  have hP0 : 0 < P := mul_pos q0 q2
  have l0p : 0 < C.l0 := by have := C.lb0; nlinarith
  have l2p : 0 < C.l2 := by have := C.lb2; nlinarith
  have ll : (1 - epsL) ^ 2 * P ≤ C.l0 * C.l2 := by
    have := mul_le_mul C.lb0 C.lb2 (by nlinarith) l0p.le
    rw [hP]; nlinarith
  have ratios : C.da ^ 2 ≤ 2 * P → C.da / C.l0 ≤ 2 ^ 1003 ∧ C.da / C.l2 ≤ 2 ^ 1003 := by
    intro d2
    refine ⟨ratio_le hd C.hi2 C.lo0 (by have := C.lb0; nlinarith) ?_,
      ratio_le hd C.hi0 C.lo2 (by have := C.lb2; nlinarith) ?_⟩
    · rw [hP] at d2; linarith [mul_comm (C.x + C.y) (C.z + C.x)]
    · rw [hP] at d2; linarith
  -- k ≤ W (1 + u)³ + u / 2^17, W = d² / (l0 l2); m ≥ (1 - k)(1 - u) - eta / 2.
  have mlow : ∀ W, C.da ^ 2 / (C.l0 * C.l2) ≤ W → C.da ^ 2 ≤ 2 * P →
      (1 - (W * (1 + u) ^ 3 + u / 2 ^ 17)) * (1 - u) - u / 2 ^ 20 ≤ circM R C.l2 C.l0 C.da ∧
        W * (1 + u) ^ 3 + u / 2 ^ 17 ≤ 1 → True := by
    intro _ _ _; exact fun _ => trivial
  clear mlow
  have m_ge : ∀ W : ℚ, C.da ^ 2 / (C.l0 * C.l2) ≤ W → C.da ^ 2 ≤ 2 * P →
      W * (1 + u) ^ 3 + u / 2 ^ 17 ≤ 1 →
      (1 - (W * (1 + u) ^ 3 + u / 2 ^ 17)) * (1 - u) - u / 2 ^ 20 ≤ circM R C.l2 C.l0 C.da := by
    intro W hW d2 h1
    obtain ⟨b0, b2⟩ := ratios d2
    have kl := k_le R l0p l2p hd b0 b2
    set k := R.rnd (R.rnd (C.da / C.l2) * R.rnd (C.da / C.l0))
    have kW : k ≤ W * (1 + u) ^ 3 + u / 2 ^ 17 := by
      have := mul_le_mul_of_nonneg_right hW (by positivity : (0 : ℚ) ≤ (1 + u) ^ 3)
      linarith
    have k1 : 0 ≤ 1 - k := by linarith
    have mg := rnd_ge R (1 - k)
    rw [abs_of_nonneg k1] at mg
    have eu := eta_u
    unfold circM
    refine le_trans ?_ (le_max_left _ _)
    have : (1 - (W * (1 + u) ^ 3 + u / 2 ^ 17)) * (1 - u) ≤ (1 - k) * (1 - u) :=
      mul_le_mul_of_nonneg_right (by linarith) (by unfold u; norm_num)
    have : u / 2 ^ 20 ≥ eta / 2 := by linarith
    nlinarith
  by_cases hn : C.x ≤ 0 ∨ C.y ≤ 0 ∨ C.z ≤ 0
  · -- Not acute: the dot at a is small.
    have sm := obtuse_small R C h0 h2 hd hdb hdc hn
    rw [← hP] at sm
    have hW : C.da ^ 2 / (C.l0 * C.l2) ≤ 14 * u / (1 - epsL) ^ 2 := by
      rw [div_le_div_iff₀ (by positivity) (by nlinarith)]
      nlinarith [mul_le_mul_of_nonneg_left ll (by positivity : (0 : ℚ) ≤ 14 * u)]
    have d2 : C.da ^ 2 ≤ 2 * P := by
      have : 14 * u ≤ 2 := by unfold u; norm_num
      nlinarith
    have h1 : 14 * u / (1 - epsL) ^ 2 * (1 + u) ^ 3 + u / 2 ^ 17 ≤ 1 := by
      rw [epsL_val, u_val']; norm_num
    have mg := m_ge _ hW d2 h1
    have Bm : 1 - 16 * u ≤ circM R C.l2 C.l0 C.da := by
      refine le_trans ?_ mg
      rw [epsL_val, u_val']; norm_num
    have fin := circ_final_up R C (by unfold u; norm_num) (by unfold u; norm_num) Bm
    refine le_trans fin ?_
    have hE := (ofDots_ge q0.le q1.le q2.le).2.1
    have ub := C.ub1
    have num : acuteWide * (1 + u) ^ 6 * (1 + epsL) ≤ (1 - 16 * u) * (1 + 1 / 2 ^ 47) := by
      unfold acuteWide; rw [epsL_val, u_val']; norm_num
    rw [div_le_iff₀ (by unfold u; norm_num)]
    have l1n : 0 ≤ C.l1 := by have := C.lb1; nlinarith
    have a := mul_le_mul_of_nonneg_left ub
      (by unfold acuteWide; positivity : (0 : ℚ) ≤ acuteWide * (1 + u) ^ 6)
    have b := mul_le_mul_of_nonneg_left num q1.le
    have c := mul_le_mul_of_nonneg_right hE
      (by unfold u; norm_num : (0 : ℚ) ≤ 8 * (1 - 16 * u) * (1 + 1 / 2 ^ 47))
    nlinarith
  · push Not at hn
    have A : Acute R C := ⟨hn.1, hn.2.1, hn.2.2, h0, h2, hd⟩
    have ds := A.dsq
    rw [← hP] at ds
    have cq := A.cos
    rw [← hP] at cq
    set X2 := C.x ^ 2
    set W := (X2 + epsL * (1 + 39 * u) * P + epsL ^ 2 * P) / ((1 - epsL) ^ 2 * P) with hWdef
    have he1 : 0 < 1 - epsL := by linarith
    have hQ : 0 < (1 - epsL) ^ 2 * P := mul_pos (pow_pos he1 2) hP0
    have hW : C.da ^ 2 / (C.l0 * C.l2) ≤ W := by
      rw [hWdef, div_le_div_iff₀ (by nlinarith) hQ]
      have : 0 ≤ X2 + epsL * (1 + 39 * u) * P + epsL ^ 2 * P := by positivity
      nlinarith [mul_le_mul ds ll (by positivity) (by positivity)]
    have d2 : C.da ^ 2 ≤ 2 * P := by
      have : X2 ≤ P / 2 := by unfold u at cq; linarith
      have : epsL * (1 + 39 * u) ≤ 1 / 4 := by rw [epsL_val, u_val']; norm_num
      have : epsL ^ 2 ≤ 1 / 4 := by rw [epsL_val]; norm_num
      nlinarith
    -- W ≤ (X2/P + 6.03u)/(1 - epsL)², and with c = X2/P ≤ (1 + 39u)/4 the bound on m.
    have hW1 : W * (1 + u) ^ 3 + u / 2 ^ 17 ≤ 1 := by
      rw [hWdef, div_mul_eq_mul_div, div_add' _ _ _ hQ.ne', div_le_one hQ]
      rw [epsL_val, u_val'] ; rw [u_val'] at cq
      ring_nf; ring_nf at cq
      nlinarith
    have mg := m_ge W hW d2 hW1
    set G := P - X2 with hG
    have hG0 : 0 < G := by rw [hG]; unfold u at cq; nlinarith
    have Bm : G / P * (1 - 15 * u) ≤ circM R C.l2 C.l0 C.da := by
      refine le_trans ?_ mg
      rw [hWdef, div_mul_eq_mul_div, div_le_iff₀ hP0]
      have e : ((1 - ((X2 + epsL * (1 + 39 * u) * P + epsL ^ 2 * P) / ((1 - epsL) ^ 2 * P) *
          (1 + u) ^ 3 + u / 2 ^ 17)) * (1 - u) - u / 2 ^ 20) * P
          = (P - (X2 + epsL * (1 + 39 * u) * P + epsL ^ 2 * P) / (1 - epsL) ^ 2 * (1 + u) ^ 3
            - u / 2 ^ 17 * P) * (1 - u) - u / 2 ^ 20 * P := by
        have : (1 - epsL) ^ 2 ≠ 0 := (pow_pos he1 2).ne'
        field_simp
        ring
      rw [e, hG]
      rw [epsL_val, u_val']; rw [u_val'] at cq
      ring_nf; ring_nf at cq
      nlinarith
    have hu15 : 0 < 1 - 15 * u := by unfold u; norm_num
    have hB1 : 1 / 2 ≤ G / P * (1 - 15 * u) := by
      rw [div_mul_eq_mul_div, le_div_iff₀ hP0]
      have g1 : P * (3 - 39 * u) / 4 ≤ G := by rw [hG]; linarith
      have g2 := mul_le_mul_of_nonneg_right g1 hu15.le
      have g3 : 1 / 2 * P ≤ P * (3 - 39 * u) / 4 * (1 - 15 * u) := by
        have : (1 : ℚ) / 2 ≤ (3 - 39 * u) / 4 * (1 - 15 * u) := by unfold u; norm_num
        have := mul_le_mul_of_nonneg_left this hP0.le
        linarith
      linarith
    have hB2 : G / P * (1 - 15 * u) ≤ 2 := by
      rw [div_mul_eq_mul_div, div_le_iff₀ hP0]
      have : G * (1 - 15 * u) ≤ P * 1 :=
        mul_le_mul (by rw [hG]; nlinarith [sq_nonneg C.x]) (by linarith) hu15.le hP0.le
      linarith
    have fin := circ_final_up R C hB1 hB2 Bm
    refine le_trans fin ?_
    have eq := ofDots_acute_eq A.hx A.hy A.hz
    rw [← hP] at eq
    have hE : ofDots C.x C.y C.z = P * (C.y + C.z) / (8 * G) := by
      rw [eq_div_iff (by positivity)]
      rw [hG, hP]; rw [hP] at eq; linear_combination eq
    have num := num_tight15
    have ub := C.ub1
    have W0 := w6_nonneg
    have a := mul_le_mul_of_nonneg_left ub W0
    have b := mul_le_mul_of_nonneg_left num q1.le
    have c : C.l1 * acuteWide * (1 + u) ^ 6 ≤ (C.y + C.z) * ((1 - 15 * u) * (1 + 1 / 2 ^ 47)) := by
      have e1 : C.l1 * acuteWide * (1 + u) ^ 6 = acuteWide * (1 + u) ^ 6 * C.l1 := by ring
      have e2 : acuteWide * (1 + u) ^ 6 * ((1 + epsL) * (C.y + C.z))
          = (C.y + C.z) * (acuteWide * (1 + u) ^ 6 * (1 + epsL)) := by ring
      linarith
    rw [hE]
    calc C.l1 * acuteWide * (1 + u) ^ 6 / (8 * (G / P * (1 - 15 * u)))
        = C.l1 * acuteWide * (1 + u) ^ 6 * (P / (8 * G * (1 - 15 * u))) := by
          field_simp
      _ ≤ (C.y + C.z) * ((1 - 15 * u) * (1 + 1 / 2 ^ 47)) * (P / (8 * G * (1 - 15 * u))) :=
          mul_le_mul_of_nonneg_right c (by positivity)
      _ = P * (C.y + C.z) / (8 * G) * (1 + 1 / 2 ^ 47) := by
          field_simp

end Triangle
