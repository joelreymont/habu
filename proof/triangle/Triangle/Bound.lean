import Triangle.Eval
import Triangle.Circle

/-!
The theorem: for finite inputs, weights at least 0, each weighted side
2^-500 to 2^500 long and no coordinate difference along an axis of weight
above 0 overflowing, INTERPOLATION-BOUND answers a finite value at least
half (sound) and at most half (1 + 2^-47) (tight).
-/

namespace Triangle

open Orient2 Orient2.V

variable (R : Rounding)

local notation "Rr" => R.toRounding

set_option exponentiation.threshold 2100 in
theorem hi_lo3 : 3 * hi ≤ 2 ^ 2004 * lo := by unfold hi lo; norm_num

set_option exponentiation.threshold 2100 in
/-- d / l at most 2^1003 when d² ≤ 3 A Q, A ≤ hi and l ≥ Q / 2 ≥ lo / 2. -/
theorem ratio_le3 {d l A Q : ℚ} (_hd : 0 < d) (hA : A ≤ hi) (hQ : lo ≤ Q) (hl : Q / 2 ≤ l)
    (hd2 : d ^ 2 ≤ 3 * (A * Q)) : d / l ≤ 2 ^ 1003 := by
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
  have c : 3 * (A * Q) ≤ 3 * hi * Q := by nlinarith
  have d' : 3 * hi * Q ≤ 2 ^ 2004 * lo * Q := mul_le_mul_of_nonneg_right hi_lo3 hQ0.le
  have e' : 2 ^ 2004 * lo * Q ≤ (2 ^ 1002 * Q) ^ 2 := by
    have e : ((2 : ℚ) ^ 1002 * Q) ^ 2 = 2 ^ 2004 * Q * Q := by
      rw [mul_pow, ← pow_mul]; ring
    rw [e]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hQ (by positivity)) hQ0.le
  linarith

/-- At corner a with x² ≤ |ab|² |ca|²: CIRCUM's ratios and quotient are small. -/
theorem circ_ok (C : Corner R) (cs : C.x ^ 2 ≤ (C.x + C.y) * (C.z + C.x)) (hd : 0 < C.da) :
    C.da / C.l2 ≤ 2 ^ 1003 ∧ C.da / C.l0 ≤ 2 ^ 1003 ∧ C.da ^ 2 / (C.l2 * C.l0) ≤ 4 := by
  have he := epsL_small
  have q0 : 0 < C.x + C.y := lt_of_lt_of_le lo_pos C.lo0
  have q2 : 0 < C.z + C.x := lt_of_lt_of_le lo_pos C.lo2
  set P := (C.x + C.y) * (C.z + C.x) with hP
  have hP0 : 0 < P := mul_pos q0 q2
  have ea : (C.da - C.x) ^ 2 ≤ epsL ^ 2 * P := C.ea
  have d3 : C.da ^ 2 ≤ 3 * P := by
    have : C.da ^ 2 ≤ 2 * C.x ^ 2 + 2 * (C.da - C.x) ^ 2 := by nlinarith [sq_nonneg (2 * C.x - C.da)]
    have he0 : 0 ≤ epsL := by unfold epsL; have := u_pos; positivity
    have : epsL ^ 2 ≤ 1 / 4 := by nlinarith
    have : epsL ^ 2 * P ≤ 1 / 4 * P := mul_le_mul_of_nonneg_right this hP0.le
    linarith
  have lb0 := C.lb0
  have lb2 := C.lb2
  refine ⟨ratio_le3 hd C.hi0 C.lo2 (by nlinarith) (by rw [hP] at d3; linarith),
    ratio_le3 hd C.hi2 C.lo0 (by nlinarith) (by rw [hP] at d3; linarith [mul_comm (C.x + C.y) (C.z + C.x)]),
    ?_⟩
  have l2p : 0 < C.l2 := by nlinarith
  have l0p : 0 < C.l0 := by nlinarith
  rw [div_le_iff₀ (by positivity)]
  have m := mul_le_mul lb2 lb0 (by nlinarith) l2p.le
  have : 3 * P ≤ 4 * ((1 - epsL) * (C.z + C.x) * ((1 - epsL) * (C.x + C.y))) := by
    rw [hP]
    have : (3 : ℚ) ≤ 4 * (1 - epsL) ^ 2 := by nlinarith
    nlinarith [mul_le_mul_of_nonneg_right this hP0.le]
  nlinarith

set_option exponentiation.threshold 1100 in
/-- The computed squares are at most 2^1002. -/
theorem Corner.small (C : Corner R) : C.l0 ≤ 2 ^ 1002 ∧ C.l1 ≤ 2 ^ 1002 ∧ C.l2 ≤ 2 ^ 1002 := by
  have he := epsL_small
  have he0 : 0 ≤ epsL := by unfold epsL; have := u_pos; positivity
  have hh : (1 + epsL) * hi ≤ 2 ^ 1002 := by
    unfold hi; rw [epsL_val]; norm_num
  have q0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have q1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have q2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  refine ⟨?_, ?_, ?_⟩
  · have := C.ub0; have := mul_le_mul_of_nonneg_left C.hi0 (by linarith : (0 : ℚ) ≤ 1 + epsL); linarith
  · have := C.ub1; have := mul_le_mul_of_nonneg_left C.hi1 (by linarith : (0 : ℚ) ≤ 1 + epsL); linarith
  · have := C.ub2; have := mul_le_mul_of_nonneg_left C.hi2 (by linarith : (0 : ℚ) ≤ 1 + epsL); linarith

theorem Corner.nonneg (C : Corner R) : 0 ≤ C.l0 ∧ 0 ≤ C.l1 ∧ 0 ≤ C.l2 := by
  have he := epsL_small
  have q0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have q1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have q2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  refine ⟨?_, ?_, ?_⟩
  · have := C.lb0; nlinarith
  · have := C.lb1; nlinarith
  · have := C.lb2; nlinarith

/-- What every branch gives: an answer within the bounds. -/
def Within (C : Corner R) (r : ℚ) : Prop :=
  ofDots C.x C.y C.z ≤ (1 - u) ^ 2 * r ∧ (1 + u) ^ 2 * r ≤ ofDots C.x C.y C.z * (1 + 1 / 2 ^ 47)

theorem rot_ofDots (C : Corner R) : ofDots C.rotate.x C.rotate.y C.rotate.z = ofDots C.x C.y C.z := by
  have q0 : 0 ≤ C.x + C.y := le_trans lo_pos.le C.lo0
  have q1 : 0 ≤ C.y + C.z := le_trans lo_pos.le C.lo1
  have q2 : 0 ≤ C.z + C.x := le_trans lo_pos.le C.lo2
  exact (ofDots_rotate q0 q1 q2).symm

theorem Within.rotate {C : Corner R} {r : ℚ} (h : Within R C.rotate r) : Within R C r := by
  unfold Within at *; rw [rot_ofDots] at h; exact h

/-- The diametral branch at a. -/
theorem diam_within (C : Corner R) (hd : C.da ≤ 0) :
    add Rr (diametral R (fin C.l1)) (fin slack) = fin (diamVal R C.l1) ∧ Within R C (diamVal R C.l1) :=
  ⟨diam_eval R C.nonneg.2.1 C.small.2.1, diam_sound R C hd, diam_tight R C⟩

/-- The circumcircle branch at a, every computed dot above 0. -/
theorem circ_within (C : Corner R) (cs : C.x ^ 2 ≤ (C.x + C.y) * (C.z + C.x))
    (h0 : C.l0 ≤ C.l1) (h2 : C.l2 ≤ C.l1) (hd : 0 < C.da) (hdb : 0 < C.db) (hdc : 0 < C.dc) :
    add Rr (circum R (fin C.l1) (fin C.l2) (fin C.l0) (fin C.da)) (fin slack)
      = fin (circVal R C.l1 C.l2 C.l0 C.da) ∧ Within R C (circVal R C.l1 C.l2 C.l0 C.da) := by
  obtain ⟨r2, r0, rq⟩ := circ_ok R C cs hd
  have he := epsL_small
  have l2p : 0 < C.l2 := by
    have := C.lb2; have := lt_of_lt_of_le lo_pos C.lo2; nlinarith
  have l0p : 0 < C.l0 := by
    have := C.lb0; have := lt_of_lt_of_le lo_pos C.lo0; nlinarith
  exact ⟨circ_eval R l2p l0p hd r2 r0 rq C.nonneg.2.1 C.small.2.1,
    circ_sound R C h0 h2 hd, circ_tight R C h0 h2 hd hdb hdc⟩

/-- SMALLEST, the slack added, answers a value within the bounds. -/
theorem smallest_within (C : Corner R) (ca : C.x ^ 2 ≤ (C.x + C.y) * (C.z + C.x))
    (cb : C.y ^ 2 ≤ (C.y + C.z) * (C.x + C.y)) (cc : C.z ^ 2 ≤ (C.z + C.x) * (C.y + C.z)) :
    ∃ r, add Rr (smallest R (fin C.l0) (fin C.l1) (fin C.l2) (fin C.da) (fin C.db) (fin C.dc))
      (fin slack) = fin r ∧ Within R C r := by
  unfold smallest
  simp only [le_eq, decide_eq_true_eq, Bool.and_eq_true]
  by_cases ha : C.da ≤ 0
  · rw [ite_eq_left ha]; exact ⟨_, diam_within R C ha⟩
  rw [ite_eq_right ha]
  by_cases hb : C.db ≤ 0
  · rw [ite_eq_left hb]
    obtain ⟨e, w⟩ := diam_within R C.rotate hb
    exact ⟨_, e, w.rotate⟩
  rw [ite_eq_right hb]
  by_cases hc : C.dc ≤ 0
  · rw [ite_eq_left hc]
    obtain ⟨e, w⟩ := diam_within R C.rotate.rotate hc
    exact ⟨_, e, w.rotate.rotate⟩
  rw [ite_eq_right hc]
  push Not at ha hb hc
  by_cases h1 : C.l0 ≤ C.l1 ∧ C.l2 ≤ C.l1
  · rw [ite_eq_left h1]
    obtain ⟨e, w⟩ := circ_within R C ca h1.1 h1.2 ha hb hc
    exact ⟨_, e, w⟩
  rw [ite_eq_right h1]
  by_cases h2 : C.l0 ≤ C.l2
  · rw [ite_eq_left h2]
    have h12 : C.l1 ≤ C.l2 := by
      by_contra h; push Not at h; exact h1 ⟨by linarith, h.le⟩
    obtain ⟨e, w⟩ := circ_within R C.rotate cb h12 h2 hb hc ha
    exact ⟨_, e, w.rotate⟩
  · rw [ite_eq_right h2]
    push Not at h2
    have h10 : C.l1 ≤ C.l0 := by
      by_contra h; push Not at h; exact h1 ⟨h.le, by linarith⟩
    obtain ⟨e, w⟩ := circ_within R C.rotate.rotate cc h2.le h10 hc ha hb
    exact ⟨_, e, w.rotate.rotate⟩

end Triangle

namespace Triangle

open Orient2 Orient2.V

/-- The theorem's range: each weighted side 2^-500 to 2^500 long, its square
2^-1000 to 2^1000, and along an axis of weight above 0 no coordinate
difference reaching Ω, so none overflows. -/
def InRange (au av bu bv cu cv qu qv : ℚ) : Prop :=
  (1 / 2 ^ 1000 ≤ dist2 qu qv bu bv au av ∧ dist2 qu qv bu bv au av ≤ 2 ^ 1000) ∧
  (1 / 2 ^ 1000 ≤ dist2 qu qv cu cv bu bv ∧ dist2 qu qv cu cv bu bv ≤ 2 ^ 1000) ∧
  (1 / 2 ^ 1000 ≤ dist2 qu qv au av cu cv ∧ dist2 qu qv au av cu cv ≤ 2 ^ 1000) ∧
  (qu = 0 ∨ (|bu - au| < Ω ∧ |cu - bu| < Ω ∧ |au - cu| < Ω)) ∧
  (qv = 0 ∨ (|bv - av| < Ω ∧ |cv - bv| < Ω ∧ |av - cv| < Ω))

variable (R : Rounding)

local notation "Rr" => R.toRounding

set_option exponentiation.threshold 1100 in
/-- A side's square in the metric of the rounded square roots, within (1 ± u)² of
the weighted one, lies in [lo, hi]. -/
theorem scaled_range {qu qv du dv : ℚ} (fqu : R.rnd qu = qu) (fqv : R.rnd qv = qv)
    (hqu : 0 ≤ qu) (hqv : 0 ≤ qv)
    (h : 1 / 2 ^ 1000 ≤ qu * du * du + qv * dv * dv ∧ qu * du * du + qv * dv * dv ≤ 2 ^ 1000) :
    let S := (du * R.sqrt qu) * (du * R.sqrt qu) + (dv * R.sqrt qv) * (dv * R.sqrt qv)
    lo ≤ S ∧ S ≤ hi ∧ (1 - u) ^ 2 * (qu * du * du + qv * dv * dv) ≤ S ∧
      S ≤ (1 + u) ^ 2 * (qu * du * du + qv * dv * dv) := by
  intro S
  have lu := R.sqrt_lo qu fqu hqu
  have lv := R.sqrt_lo qv fqv hqv
  have hu' := R.sqrt_hi qu fqu hqu
  have hv' := R.sqrt_hi qv fqv hqv
  have e : S = R.sqrt qu ^ 2 * (du * du) + R.sqrt qv ^ 2 * (dv * dv) := by simp only [S]; ring
  have a1 := mul_le_mul_of_nonneg_right lu (mul_self_nonneg du)
  have a2 := mul_le_mul_of_nonneg_right lv (mul_self_nonneg dv)
  have b1 := mul_le_mul_of_nonneg_right hu' (mul_self_nonneg du)
  have b2 := mul_le_mul_of_nonneg_right hv' (mul_self_nonneg dv)
  have lo' : (1 - u) ^ 2 * (qu * du * du + qv * dv * dv) ≤ S := by rw [e]; nlinarith
  have hi' : S ≤ (1 + u) ^ 2 * (qu * du * du + qv * dv * dv) := by rw [e]; nlinarith
  refine ⟨?_, ?_, lo', hi'⟩
  · have : lo ≤ (1 - u) ^ 2 * (1 / 2 ^ 1000) := by unfold lo u; norm_num
    have := mul_le_mul_of_nonneg_left h.1 (sq_nonneg (1 - u))
    linarith
  · have : (1 + u) ^ 2 * 2 ^ 1000 ≤ hi := by unfold hi u; norm_num
    have := mul_le_mul_of_nonneg_left h.2 (sq_nonneg (1 + u))
    linarith

set_option exponentiation.threshold 1100 in
theorem part_small {X Y : ℚ} (h : X * X + Y * Y ≤ hi) : |X| ≤ 2 ^ 501 ∧ |Y| ≤ 2 ^ 501 := by
  have hx : |X| ^ 2 ≤ (2 ^ 501) ^ 2 := by
    rw [sq_abs]; unfold hi at h; nlinarith [mul_self_nonneg Y, show ((2 : ℚ) ^ 501) ^ 2 = 2 ^ 1002 by norm_num]
  have hy : |Y| ^ 2 ≤ (2 ^ 501) ^ 2 := by
    rw [sq_abs]; unfold hi at h; nlinarith [mul_self_nonneg X, show ((2 : ℚ) ^ 501) ^ 2 = 2 ^ 1002 by norm_num]
  exact ⟨(pow_le_pow_iff_left₀ (abs_nonneg _) (by positivity) (by norm_num)).mp hx,
    (pow_le_pow_iff_left₀ (abs_nonneg _) (by positivity) (by norm_num)).mp hy⟩

theorem cs2 (a b c d : ℚ) : (a * b + c * d) ^ 2 ≤ (a * a + c * c) * (b * b + d * d) := by
  nlinarith [sq_nonneg (a * d - c * b)]

/-- SMALLEST from the corner's values and bounds, each named. -/
theorem corner_within {x y z l0 l1 l2 da db dc : ℚ}
    (lo0 : lo ≤ x + y) (lo1 : lo ≤ y + z) (lo2 : lo ≤ z + x)
    (hi0 : x + y ≤ hi) (hi1 : y + z ≤ hi) (hi2 : z + x ≤ hi)
    (e0 : |l0 - (x + y)| ≤ epsL * (x + y)) (e1 : |l1 - (y + z)| ≤ epsL * (y + z))
    (e2 : |l2 - (z + x)| ≤ epsL * (z + x))
    (ea : (da - x) ^ 2 ≤ epsL ^ 2 * ((x + y) * (z + x)))
    (eb : (db - y) ^ 2 ≤ epsL ^ 2 * ((y + z) * (x + y)))
    (ec : (dc - z) ^ 2 ≤ epsL ^ 2 * ((z + x) * (y + z)))
    (v0 : R.rnd l0 = l0) (v1 : R.rnd l1 = l1) (v2 : R.rnd l2 = l2)
    (ca : x ^ 2 ≤ (x + y) * (z + x)) (cb : y ^ 2 ≤ (y + z) * (x + y))
    (cc : z ^ 2 ≤ (z + x) * (y + z)) :
    ∃ r, add Rr (smallest R (fin l0) (fin l1) (fin l2) (fin da) (fin db) (fin dc)) (fin slack)
      = fin r ∧ ofDots x y z ≤ (1 - u) ^ 2 * r ∧ (1 + u) ^ 2 * r ≤ ofDots x y z * (1 + 1 / 2 ^ 47) :=
  smallest_within R ⟨x, y, z, l0, l1, l2, da, db, dc, lo0, lo1, lo2, hi0, hi1, hi2, e0, e1, e2,
    ea, eb, ec, v0, v1, v2⟩ ca cb cc

set_option maxHeartbeats 1000000 in
set_option exponentiation.threshold 1100 in
/-- INTERPOLATION-BOUND in range: finite, sound and tight. -/
theorem bound_spec {au av bu bv cu cv qu qv : ℚ}
    (fau : R.rnd au = au) (fav : R.rnd av = av) (fbu : R.rnd bu = bu) (fbv : R.rnd bv = bv)
    (fcu : R.rnd cu = cu) (fcv : R.rnd cv = cv) (fqu : R.rnd qu = qu)
    (fqv : R.rnd qv = qv) (hqu : 0 ≤ qu) (hqv : 0 ≤ qv)
    (hr : InRange au av bu bv cu cv qu qv) :
    ∃ r, bound R (fin au) (fin av) (fin bu) (fin bv) (fin cu) (fin cv) (fin qu) (fin qv)
        = some (fin r) ∧
      half au av bu bv cu cv qu qv ≤ r ∧ r ≤ half au av bu bv cu cv qu qv * (1 + 1 / 2 ^ 47) := by
  obtain ⟨s0, s1, s2, ou, ov⟩ := hr
  unfold dist2 inner at s0 s1 s2
  set su := R.sqrt qu with hsu
  set sv := R.sqrt qv with hsv
  -- The scaled sides.
  have k0 := scaled_range R (du := bu - au) (dv := bv - av) fqu fqv hqu hqv s0
  have k1 := scaled_range R (du := cu - bu) (dv := cv - bv) fqu fqv hqu hqv s1
  have k2 := scaled_range R (du := au - cu) (dv := av - cv) fqu fqv hqu hqv s2
  simp only [] at k0 k1 k2
  rw [← hsu, ← hsv] at k0 k1 k2
  obtain ⟨m0u, m0v⟩ := part_small k0.2.1
  obtain ⟨m1u, m1v⟩ := part_small k1.2.1
  obtain ⟨m2u, m2v⟩ := part_small k2.2.1
  have du : ∀ {a0 a1 : ℚ}, (|bu - au| < Ω ∧ |cu - bu| < Ω ∧ |au - cu| < Ω → |a1 - a0| < Ω) →
      qu = 0 ∨ |a1 - a0| < Ω := fun h => ou.imp id h
  have dv : ∀ {a0 a1 : ℚ}, (|bv - av| < Ω ∧ |cv - bv| < Ω ∧ |av - cv| < Ω → |a1 - a0| < Ω) →
      qv = 0 ∨ |a1 - a0| < Ω := fun h => ov.imp id h
  obtain ⟨x0u, p0u, n0u, v0u, b0u⟩ := part_eval R fau fbu fqu hqu (du fun h => h.1) m0u
  obtain ⟨x0v, p0v, n0v, v0v, b0v⟩ := part_eval R fav fbv fqv hqv (dv fun h => h.1) m0v
  obtain ⟨x1u, p1u, n1u, v1u, b1u⟩ := part_eval R fbu fcu fqu hqu (du fun h => h.2.1) m1u
  obtain ⟨x1v, p1v, n1v, v1v, b1v⟩ := part_eval R fbv fcv fqv hqv (dv fun h => h.2.1) m1v
  obtain ⟨x2u, p2u, n2u, v2u, b2u⟩ := part_eval R fcu fau fqu hqu (du fun h => h.2.2) m2u
  obtain ⟨x2v, p2v, n2v, v2v, b2v⟩ := part_eval R fcv fav fqv hqv (dv fun h => h.2.2) m2v
  -- The exact dots in the scaled metric.
  set X0u := (bu - au) * su
  set X0v := (bv - av) * sv
  set X1u := (cu - bu) * su
  set X1v := (cv - bv) * sv
  set X2u := (au - cu) * su
  set X2v := (av - cv) * sv
  have L0 : -(X2u * X0u + X2v * X0v) + -(X0u * X1u + X0v * X1v) = X0u * X0u + X0v * X0v := by ring
  have L1 : -(X0u * X1u + X0v * X1v) + -(X1u * X2u + X1v * X2v) = X1u * X1u + X1v * X1v := by ring
  have L2 : -(X1u * X2u + X1v * X2v) + -(X2u * X0u + X2v * X0v) = X2u * X2u + X2v * X2v := by ring
  have hh : half au av bu bv cu cv (su ^ 2) (sv ^ 2)
      = ofDots (-(X2u * X0u + X2v * X0v)) (-(X0u * X1u + X0v * X1v)) (-(X1u * X2u + X1v * X2v)) := by
    have ha : inner (su ^ 2) (sv ^ 2) (bu - au) (bv - av) (cu - au) (cv - av)
        = -(X2u * X0u + X2v * X0v) := by simp only [inner, X0u, X0v, X2u, X2v]; ring
    have hb : inner (su ^ 2) (sv ^ 2) (au - bu) (av - bv) (cu - bu) (cv - bv)
        = -(X0u * X1u + X0v * X1v) := by simp only [inner, X0u, X0v, X1u, X1v]; ring
    have hc : inner (su ^ 2) (sv ^ 2) (au - cu) (av - cv) (bu - cu) (bv - cv)
        = -(X1u * X2u + X1v * X2v) := by simp only [inner, X1u, X1v, X2u, X2v]; ring
    unfold half; rw [ha, hb, hc]
  clear_value X0u X0v X1u X1v X2u X2v
  have e0 := sqSide_close R n0u n0v k0.1
  have e1 := sqSide_close R n1u n1v k1.1
  have e2 := sqSide_close R n2u n2v k2.1
  have ea := dot_close R n0u n0v n2u n2v k0.1 k2.1
  have eb := dot_close R n1u n1v n0u n0v k1.1 k0.1
  have ec := dot_close R n2u n2v n1u n1v k2.1 k1.1
  have ca' : (-(X2u * X0u + X2v * X0v)) ^ 2
      ≤ (-(X2u * X0u + X2v * X0v) + -(X0u * X1u + X0v * X1v))
        * (-(X1u * X2u + X1v * X2v) + -(X2u * X0u + X2v * X0v)) := by
    rw [L0, L2, neg_sq]
    have := cs2 X2u X0u X2v X0v
    linarith [mul_comm (X0u * X0u + X0v * X0v) (X2u * X2u + X2v * X2v)]
  have cb' : (-(X0u * X1u + X0v * X1v)) ^ 2
      ≤ (-(X0u * X1u + X0v * X1v) + -(X1u * X2u + X1v * X2v))
        * (-(X2u * X0u + X2v * X0v) + -(X0u * X1u + X0v * X1v)) := by
    rw [L1, L0, neg_sq]
    have := cs2 X0u X1u X0v X1v
    linarith [mul_comm (X0u * X0u + X0v * X0v) (X1u * X1u + X1v * X1v)]
  have cc' : (-(X1u * X2u + X1v * X2v)) ^ 2
      ≤ (-(X1u * X2u + X1v * X2v) + -(X2u * X0u + X2v * X0v))
        * (-(X0u * X1u + X0v * X1v) + -(X1u * X2u + X1v * X2v)) := by
    rw [L2, L1, neg_sq]
    have := cs2 X1u X2u X1v X2v
    linarith [mul_comm (X1u * X1u + X1v * X1v) (X2u * X2u + X2v * X2v)]
  obtain ⟨r, hrv, hs, ht⟩ := corner_within R (l0 := sqSide R x0u x0v) (l1 := sqSide R x1u x1v)
    (l2 := sqSide R x2u x2v) (da := dotNeg R x2u x2v x0u x0v) (db := dotNeg R x0u x0v x1u x1v)
    (dc := dotNeg R x1u x1v x2u x2v)
    (by rw [L0]; exact k0.1) (by rw [L1]; exact k1.1) (by rw [L2]; exact k2.1)
    (by rw [L0]; exact k0.2.1) (by rw [L1]; exact k1.2.1) (by rw [L2]; exact k2.2.1)
    (by rw [L0]; exact e0) (by rw [L1]; exact e1) (by rw [L2]; exact e2)
    (by rw [L0, L2]; exact ea) (by rw [L1, L0]; exact eb) (by rw [L2, L1]; exact ec)
    (R.idem _) (R.idem _) (R.idem _) ca' cb' cc'
  refine ⟨r, ?_, ?_⟩
  · -- The word reaches SMALLEST with these values.
    unfold bound
    have dom : inDomain R (fin au) (fin av) (fin bu) (fin bv) (fin cu) (fin cv) (fin qu) (fin qv)
        = true := by
      unfold inDomain; simp [finite_fin, le_eq, hqu, hqv]
    have pt : point (fin au) (fin av) (fin bu) (fin bv) (fin cu) (fin cv) (fin qu) (fin qv)
        = false := by
      rw [Bool.eq_false_iff]
      intro h
      unfold point at h
      simp only [eq_eq, Bool.and_eq_true, Bool.or_eq_true, decide_eq_true_eq] at h
      obtain ⟨hu', hv'⟩ := h
      have zu : qu * (bu - au) * (bu - au) = 0 := by
        rcases hu' with h | ⟨h, -⟩ <;> simp [h]
      have zv : qv * (bv - av) * (bv - av) = 0 := by
        rcases hv' with h | ⟨h, -⟩ <;> simp [h]
      have : (0 : ℚ) < 1 / 2 ^ 1000 := by positivity
      linarith [s0.1]
    rw [dom, pt]
    simp only [Bool.not_true, Bool.false_eq_true, ite_false]
    unfold side2 enclose
    rw [p0u, p0v, p1u, p1v, p2u, p2v]
    obtain ⟨d00, -⟩ := dot2_eval R b0u b0v b0u b0v
    obtain ⟨d11, -⟩ := dot2_eval R b1u b1v b1u b1v
    obtain ⟨d22, -⟩ := dot2_eval R b2u b2v b2u b2v
    obtain ⟨d20, -⟩ := dot2_eval R b2u b2v b0u b0v
    obtain ⟨d01, -⟩ := dot2_eval R b0u b0v b1u b1v
    obtain ⟨d12, -⟩ := dot2_eval R b1u b1v b2u b2v
    rw [d00, d11, d22, d20, d01, d12, neg_fin, neg_fin, neg_fin]
    exact congrArg some hrv
  · have hu := u_pos
    have u1 : (0 : ℚ) < (1 - u) ^ 2 := by unfold u; norm_num
    have u2 : (0 : ℚ) < (1 + u) ^ 2 := by positivity
    have lu : (1 - u) ^ 2 * qu ≤ su ^ 2 := R.sqrt_lo qu fqu hqu
    have lv : (1 - u) ^ 2 * qv ≤ sv ^ 2 := R.sqrt_lo qv fqv hqv
    have gu : su ^ 2 ≤ (1 + u) ^ 2 * qu := R.sqrt_hi qu fqu hqu
    have gv : sv ^ 2 ≤ (1 + u) ^ 2 * qv := R.sqrt_hi qv fqv hqv
    have m1 := half_mono (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu) (cv := cv)
      (qu' := 1 / (1 - u) ^ 2 * su ^ 2) (qv' := 1 / (1 - u) ^ 2 * sv ^ 2) hqu hqv
      (by rw [div_mul_eq_mul_div, one_mul, le_div_iff₀ u1]; linarith)
      (by rw [div_mul_eq_mul_div, one_mul, le_div_iff₀ u1]; linarith)
    rw [half_scale (by positivity) (sq_nonneg _) (sq_nonneg _), hh] at m1
    have m2 := half_mono (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu) (cv := cv)
      (sq_nonneg su) (sq_nonneg sv) gu gv
    rw [half_scale u2 hqu hqv, hh] at m2
    constructor
    · have : 1 / (1 - u) ^ 2 * ofDots (-(X2u * X0u + X2v * X0v)) (-(X0u * X1u + X0v * X1v))
          (-(X1u * X2u + X1v * X2v)) ≤ r := by
        rw [div_mul_eq_mul_div, one_mul, div_le_iff₀ u1]; linarith
      linarith
    · have a : (1 + u) ^ 2 * r ≤ (1 + u) ^ 2 * (half au av bu bv cu cv qu qv * (1 + 1 / 2 ^ 47)) := by
        have := mul_le_mul_of_nonneg_right m2 (by positivity : (0 : ℚ) ≤ 1 + 1 / 2 ^ 47)
        linarith
      exact le_of_mul_le_mul_left a u2

end Triangle

namespace Triangle

open Orient2 Orient2.V

variable (R : Rounding)

theorem finite_iff (x : V) : finite R x = true ↔ ∃ a, x = fin a := by
  cases x with
  | fin a => exact ⟨fun _ => ⟨a, rfl⟩, fun _ => finite_fin R a⟩
  | inf s => simp [finite, mul, F.eq]
  | nan => simp [finite, mul, F.eq]

/-- IN-DOMAIN? holds exactly when every input is finite and both weights at
least 0. -/
theorem inDomain_iff (au av bu bv cu cv qu qv : V) :
    inDomain R au av bu bv cu cv qu qv = true ↔
      ∃ a1 a2 b1 b2 c1 c2 q1 q2 : ℚ, au = fin a1 ∧ av = fin a2 ∧ bu = fin b1 ∧ bv = fin b2 ∧
        cu = fin c1 ∧ cv = fin c2 ∧ qu = fin q1 ∧ qv = fin q2 ∧ 0 ≤ q1 ∧ 0 ≤ q2 := by
  unfold inDomain
  simp only [Bool.and_eq_true, finite_iff]
  constructor
  · rintro ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨a1, rfl⟩, a2, rfl⟩, b1, rfl⟩, b2, rfl⟩, c1, rfl⟩, c2, rfl⟩, q1, rfl⟩, q2, rfl⟩,
      h1⟩, h2⟩
    exact ⟨a1, a2, b1, b2, c1, c2, q1, q2, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl,
      by simpa [le_eq] using h1, by simpa [le_eq] using h2⟩
  · rintro ⟨a1, a2, b1, b2, c1, c2, q1, q2, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, h1, h2⟩
    exact ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨a1, rfl⟩, a2, rfl⟩, b1, rfl⟩, b2, rfl⟩, c1, rfl⟩, c2, rfl⟩, q1, rfl⟩, q2, rfl⟩,
      by simpa [le_eq] using h1⟩, by simpa [le_eq] using h2⟩

/-- The word throws FMATH:E-DOMAIN exactly when an input is infinite or NaN
or a weight is below 0. -/
theorem bound_none_iff (au av bu bv cu cv qu qv : V) :
    bound R au av bu bv cu cv qu qv = none ↔ inDomain R au av bu bv cu cv qu qv = false := by
  unfold bound
  cases h : inDomain R au av bu bv cu cv qu qv
  · simp
  · simp only [Bool.not_true, Bool.false_eq_true, ite_false]
    split <;> simp

end Triangle
