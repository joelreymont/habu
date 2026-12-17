import Orient2.Model

/-!
ORIENT2's filter (src/lib/predicates.f, ORIENT-FILTER and DECIDED) answers
only the specification's sign.
-/

namespace Orient2

open V

/-- predicates.f's ORIENT-A, 3u + 32u^2. -/
def A : ℚ := 3 * u + 32 * u ^ 2

/-- predicates.f's ORIENT-FILTER and DECIDED, operation for operation:
l = (ax - cx)(by - cy), r = (ay - cy)(bx - cx), bound = (|l| + |r|) A + eta 4,
then 1 when bound < l - r, -1 when l - r < -bound, none otherwise. -/
def filter (R : Rounding) (ax ay bx by_ cx cy : V) : Option Int :=
  let l := mul R (sub R ax cx) (sub R by_ cy)
  let r := mul R (sub R ay cy) (sub R bx cx)
  let bound := add R (mul R (add R (abs l) (abs r)) (fin A)) (mul R (fin eta) (fin 4))
  let d := sub R l r
  if lt bound d then some 1 else if lt d (neg bound) then some (-1) else none

/-! The constants are the doubles the compiled filter loads. -/

theorem A_bits : decode 0x3CB8000000000008 = some A := by
  norm_num [decode, A, u]

set_option exponentiation.threshold 1100 in
theorem eta_bits : decode 1 = some eta := by
  norm_num [decode, eta]

theorem four_bits : decode 0x4010000000000000 = some 4 := by
  norm_num [decode]

/-! Facts of a rounding. -/

namespace Rounding

variable (R : Rounding)

theorem rnd_zero : R.rnd 0 = 0 := by
  have h := R.odd 0
  rw [neg_zero] at h
  linarith

theorem rnd_nonneg {x : ℚ} (h : 0 ≤ x) : 0 ≤ R.rnd x := by
  have := R.mono h
  rwa [rnd_zero] at this

theorem float_neg {a : ℚ} (h : R.rnd a = a) : R.rnd (-a) = -a := by
  rw [R.odd, h]

theorem float_abs {a : ℚ} (h : R.rnd a = a) : R.rnd |a| = |a| := by
  rcases abs_choice a with h' | h' <;> rw [h']
  · exact h
  · exact R.float_neg h

end Rounding

/-! Inverting the operations: a finite result had finite operands. -/

section Invert

variable (R : Rounding)

theorem round_fin {x z : ℚ} (h : V.round R x = fin z) : |x| < Ω ∧ z = R.rnd x := by
  unfold V.round at h
  split_ifs at h with hx
  · cases h
    exact ⟨hx, rfl⟩

theorem add_fin {x y : V} {z : ℚ} (h : add R x y = fin z) :
    ∃ a b, x = fin a ∧ y = fin b ∧ |a + b| < Ω ∧ z = R.rnd (a + b) := by
  cases x with
  | fin a =>
    cases y with
    | fin b => exact ⟨a, b, rfl, rfl, round_fin R h⟩
    | inf s => cases h
    | nan => cases h
  | inf s =>
    cases y with
    | fin b => cases h
    | inf t =>
      simp only [add] at h
      split at h <;> cases h
    | nan => cases h
  | nan => cases y <;> cases h

theorem neg_fin {y : V} {b : ℚ} (h : neg y = fin b) : y = fin (-b) := by
  cases y with
  | fin c =>
    simp only [neg, fin.injEq] at h
    subst h
    simp
  | inf s => cases h
  | nan => cases h

theorem sub_fin {x y : V} {z : ℚ} (h : sub R x y = fin z) :
    ∃ a c, x = fin a ∧ y = fin c ∧ |a - c| < Ω ∧ z = R.rnd (a + -c) := by
  obtain ⟨a, b, hx, hy, hΩ, hz⟩ := add_fin R h
  refine ⟨a, -b, hx, neg_fin hy, ?_, ?_⟩
  · simpa [sub_eq_add_neg] using hΩ
  · simpa using hz

theorem mul_fin {x y : V} {z : ℚ} (h : mul R x y = fin z) :
    ∃ a b, x = fin a ∧ y = fin b ∧ |a * b| < Ω ∧ z = R.rnd (a * b) := by
  cases x with
  | fin a =>
    cases y with
    | fin b => exact ⟨a, b, rfl, rfl, round_fin R h⟩
    | inf s =>
      simp only [mul] at h
      split at h <;> cases h
    | nan => cases h
  | inf s =>
    cases y with
    | fin b =>
      simp only [mul] at h
      split at h <;> cases h
    | inf t => cases h
    | nan => cases h
  | nan => cases y <;> cases h

theorem abs_fin {x : V} {z : ℚ} (h : abs x = fin z) : ∃ a, x = fin a ∧ z = |a| := by
  cases x with
  | fin a =>
    simp only [V.abs, fin.injEq] at h
    exact ⟨a, rfl, h.symm⟩
  | inf s => cases h
  | nan => cases h

end Invert

/-! The bound is never minus infinity. -/

section Sign

variable (R : Rounding)

/-- Not below zero: a finite value at least zero, plus infinity or a NaN. -/
def NonNeg : V → Prop
  | fin a => 0 ≤ a
  | inf s => s = false
  | nan => True

theorem abs_nn (x : V) : NonNeg (abs x) := by
  cases x <;> simp [V.abs, NonNeg]

theorem round_nn {x : ℚ} (hx : 0 ≤ x) : NonNeg (V.round R x) := by
  unfold V.round
  split_ifs
  · exact R.rnd_nonneg hx
  · simp only [NonNeg, decide_eq_false_iff_not, not_lt]
    exact hx

theorem add_nn {x y : V} (hx : NonNeg x) (hy : NonNeg y) : NonNeg (add R x y) := by
  cases x with
  | fin a =>
    cases y with
    | fin b =>
      simp only [NonNeg] at hx hy
      exact round_nn R (add_nonneg hx hy)
    | inf t => exact hy
    | nan => trivial
  | inf s =>
    cases y with
    | fin b => exact hx
    | inf t =>
      simp only [NonNeg] at hx hy
      subst hx hy
      simp [add, NonNeg]
    | nan => trivial
  | nan => cases y <;> trivial

theorem mul_nn {x : V} (hx : NonNeg x) {c : ℚ} (hc : 0 < c) : NonNeg (mul R x (fin c)) := by
  cases x with
  | fin a =>
    simp only [NonNeg] at hx
    exact round_nn R (mul_nonneg hx hc.le)
  | inf s =>
    simp only [NonNeg] at hx
    subst hx
    have : ¬ c < 0 := not_lt.mpr hc.le
    simp [mul, NonNeg, hc.ne', this]
  | nan => trivial

theorem decided_fin {b d : V} (hb : NonNeg b) (h : lt b d = true ∨ lt d (neg b) = true) :
    ∃ B, b = fin B := by
  cases b with
  | fin B => exact ⟨B, rfl⟩
  | inf s =>
    simp only [NonNeg] at hb
    subst hb
    cases d with
    | fin _ => simp [lt, neg] at h
    | inf t => cases t <;> simp [lt, neg] at h
    | nan => simp [lt] at h
  | nan => cases d <;> simp [lt, neg] at h

end Sign

/-! The error bound. -/

theorem u_val : u = 1 / 9007199254740992 := by norm_num [u]

theorem eta_pos : 0 < eta := by norm_num [eta]

/-- Rounded factors, then a rounded product: (1 + u)^3 - 1 relative, plus
half the least subnormal. -/
theorem prod_err {x y x' y' p : ℚ} (hx : |x' - x| ≤ u * |x|) (hy : |y' - y| ≤ u * |y|)
    (hp : |p - x' * y'| ≤ u * |x' * y'| + eta / 2) :
    |p - x * y| ≤ (3 * u + 3 * u ^ 2 + u ^ 3) * |x * y| + eta / 2 := by
  have hu : 0 ≤ u := by norm_num [u]
  have h1 : |x' * y' - x * y| ≤ (2 * u + u ^ 2) * |x * y| := by
    calc |x' * y' - x * y|
        = |(x' - x) * y + x * (y' - y) + (x' - x) * (y' - y)| := by ring_nf
      _ ≤ |(x' - x) * y| + |x * (y' - y)| + |(x' - x) * (y' - y)| := abs_add_three _ _ _
      _ = |x' - x| * |y| + |x| * |y' - y| + |x' - x| * |y' - y| := by simp only [abs_mul]
      _ ≤ (u * |x|) * |y| + |x| * (u * |y|) + (u * |x|) * (u * |y|) := by gcongr
      _ = (2 * u + u ^ 2) * |x * y| := by rw [abs_mul]; ring
  have h2 : |x' * y'| ≤ (1 + u) ^ 2 * |x * y| := by
    have h := abs_add_le (x * y) (x' * y' - x * y)
    rw [add_sub_cancel] at h
    nlinarith [abs_nonneg (x * y)]
  have h3 : u * |x' * y'| ≤ u * ((1 + u) ^ 2 * |x * y|) := mul_le_mul_of_nonneg_left h2 hu
  calc |p - x * y| = |(p - x' * y') + (x' * y' - x * y)| := by ring_nf
    _ ≤ |p - x' * y'| + |x' * y' - x * y| := abs_add_le _ _
    _ ≤ (3 * u + 3 * u ^ 2 + u ^ 3) * |x * y| + eta / 2 := by nlinarith

/-- The filter's bound is at least |l - r - det| for the computed l and r, their difference unrounded. -/
theorem bound_covers {ax ay bx by_ cx cy a1 b1 a2 b2 l r s m e B : ℚ}
    (h1 : |a1 - (ax - cx)| ≤ u * |ax - cx|) (h2 : |b1 - (by_ - cy)| ≤ u * |by_ - cy|)
    (h3 : |a2 - (ay - cy)| ≤ u * |ay - cy|) (h4 : |b2 - (bx - cx)| ≤ u * |bx - cx|)
    (hl : |l - a1 * b1| ≤ u * |a1 * b1| + eta / 2)
    (hr : |r - a2 * b2| ≤ u * |a2 * b2| + eta / 2)
    (hs : |s - (|l| + |r|)| ≤ u * |(|l| + |r|)|)
    (hm : |m - s * A| ≤ u * |s * A| + eta / 2)
    (he : |e - eta * 4| ≤ u * |eta * 4| + eta / 2)
    (hB : |B - (m + e)| ≤ u * |m + e|) :
    |(l - r) - det ax ay bx by_ cx cy| ≤ B := by
  have pl := prod_err h1 h2 hl
  have pr := prod_err h3 h4 hr
  have heta := eta_pos
  set P := |(ax - cx) * (by_ - cy)|
  set Q := |(ay - cy) * (bx - cx)|
  have hA : A = 3 / 9007199254740992 + 32 / 9007199254740992 ^ 2 := by
    rw [A, u_val]; ring
  rw [u_val] at pl pr hs hm he hB
  rw [hA] at hm
  -- The error of l - r.
  have hD : |(l - r) - det ax ay bx by_ cx cy|
      ≤ |l - (ax - cx) * (by_ - cy)| + |r - (ay - cy) * (bx - cx)| := by
    have : (l - r) - det ax ay bx by_ cx cy
        = (l - (ax - cx) * (by_ - cy)) - (r - (ay - cy) * (bx - cx)) := by
      unfold det; ring
    rw [this]
    exact abs_sub _ _
  -- |l| and |r| from below.
  have hlP : P - |l| ≤ |l - (ax - cx) * (by_ - cy)| := by
    have := abs_sub_abs_le_abs_sub ((ax - cx) * (by_ - cy)) l
    rwa [abs_sub_comm] at this
  have hrQ : Q - |r| ≤ |r - (ay - cy) * (bx - cx)| := by
    have := abs_sub_abs_le_abs_sub ((ay - cy) * (bx - cx)) r
    rwa [abs_sub_comm] at this
  have hP : 0 ≤ P := abs_nonneg _
  have hQ : 0 ≤ Q := abs_nonneg _
  have hlr : 0 ≤ |l| + |r| := by positivity
  rw [abs_of_nonneg hlr] at hs
  have hs' := (abs_le.mp hs).1
  have hs0 : 0 ≤ s := by nlinarith
  have hsA : 0 ≤ s * (3 / 9007199254740992 + 32 / 9007199254740992 ^ 2) := by positivity
  rw [abs_of_nonneg hsA] at hm
  have hm' := (abs_le.mp hm).1
  rw [abs_of_nonneg (by positivity : (0 : ℚ) ≤ eta * 4)] at he
  have he' := (abs_le.mp he).1
  have hme : 0 ≤ m + e := by nlinarith
  rw [abs_of_nonneg hme] at hB
  have hB' := (abs_le.mp hB).1
  have pl' := pl
  have pr' := pr
  nlinarith

theorem A_pos : 0 < A := by norm_num [A, u]

/-- The filter answers only the specification's sign: whenever it answers,
every input is finite and the answer is ORIENT2 of the inputs' values. The
inputs are binary64 values: each finite one is a value of the rounding. -/
theorem filter_sound (R : Rounding) {ax ay bx by_ cx cy : V} {s : Int}
    (hax : ∀ q, ax = fin q → R.rnd q = q) (hay : ∀ q, ay = fin q → R.rnd q = q)
    (hbx : ∀ q, bx = fin q → R.rnd q = q) (hby : ∀ q, by_ = fin q → R.rnd q = q)
    (hcx : ∀ q, cx = fin q → R.rnd q = q) (hcy : ∀ q, cy = fin q → R.rnd q = q)
    (h : filter R ax ay bx by_ cx cy = some s) :
    ∃ qax qay qbx qby qcx qcy : ℚ,
      ax = fin qax ∧ ay = fin qay ∧ bx = fin qbx ∧ by_ = fin qby ∧
      cx = fin qcx ∧ cy = fin qcy ∧ s = orient qax qay qbx qby qcx qcy := by
  simp only [filter] at h
  generalize hl : mul R (sub R ax cx) (sub R by_ cy) = l at h
  generalize hr : mul R (sub R ay cy) (sub R bx cx) = r at h
  generalize hm : mul R (add R (abs l) (abs r)) (fin A) = M at h
  generalize he : mul R (fin eta) (fin 4) = E at h
  generalize hb : add R M E = bound at h
  generalize hd : sub R l r = d at h
  have hdec : lt bound d = true ∨ lt d (neg bound) = true := by
    by_cases h1 : lt bound d = true
    · exact Or.inl h1
    · by_cases h2 : lt d (neg bound) = true
      · exact Or.inr h2
      · simp [h1, h2] at h
  have hEnn : NonNeg E := by
    rw [← he]
    exact round_nn R (by have := eta_pos; positivity)
  have hMnn : NonNeg M := by
    rw [← hm]
    exact mul_nn R (add_nn R (abs_nn _) (abs_nn _)) A_pos
  obtain ⟨B, rfl⟩ := decided_fin (hb ▸ add_nn R hMnn hEnn) hdec
  obtain ⟨m, e, rfl, rfl, -, hBv⟩ := add_fin R hb
  change V.round R (eta * 4) = fin e at he
  obtain ⟨-, hev⟩ := round_fin R he
  obtain ⟨sv, A', hsv, hA', -, hmv⟩ := mul_fin R hm
  injection hA' with hA'
  subst hA'
  obtain ⟨p, q, hp, hq, hpqΩ, hsvv⟩ := add_fin R hsv
  obtain ⟨L, rfl, rfl⟩ := abs_fin hp
  obtain ⟨Rr, rfl, rfl⟩ := abs_fin hq
  obtain ⟨a1, b1, ha1, hb1, -, hLv⟩ := mul_fin R hl
  obtain ⟨xa, xc, rfl, rfl, -, ha1v⟩ := sub_fin R ha1
  obtain ⟨yb, yc, rfl, rfl, -, hb1v⟩ := sub_fin R hb1
  obtain ⟨a2, b2, ha2, hb2, -, hRv⟩ := mul_fin R hr
  obtain ⟨ya, yc', rfl, hcy', -, ha2v⟩ := sub_fin R ha2
  injection hcy' with hcy'
  subst hcy'
  obtain ⟨xb, xc', rfl, hcx', -, hb2v⟩ := sub_fin R hb2
  injection hcx' with hcx'
  subst hcx'
  have fa := hax xa rfl
  have fb := hbx xb rfl
  have fc := hcx xc rfl
  have ga := hay ya rfl
  have gb := hby yb rfl
  have gc := hcy yc rfl
  have hlt : |L + -Rr| < Ω :=
    calc |L + -Rr| ≤ |L| + |-Rr| := abs_add_le _ _
      _ = |L| + |Rr| := by rw [abs_neg]
      _ ≤ |(|L| + |Rr|)| := le_abs_self _
      _ < Ω := hpqΩ
  have hdv : d = fin (R.rnd (L + -Rr)) := by
    rw [← hd]
    change V.round R (L + -Rr) = _
    simp [V.round, hlt]
  subst hdv
  refine ⟨xa, ya, xb, yb, xc, yc, rfl, rfl, rfl, rfl, rfl, rfl, ?_⟩
  have diff : ∀ {x y z : ℚ}, R.rnd x = x → R.rnd y = y → z = R.rnd (x + -y) →
      |z - (x - y)| ≤ u * |x - y| := by
    intro x y z hx hy hz
    subst hz
    rw [sub_eq_add_neg x y]
    exact R.errSum x (-y) hx (R.float_neg hy)
  have prod : ∀ {x z : ℚ}, z = R.rnd x → |z - x| ≤ u * |x| + eta / 2 := by
    intro x z hz
    subst hz
    exact R.err x
  have fL : R.rnd L = L := by rw [hLv, R.idem]
  have fR : R.rnd Rr = Rr := by rw [hRv, R.idem]
  have fm : R.rnd m = m := by rw [hmv, R.idem]
  have fe : R.rnd e = e := by rw [hev, R.idem]
  have fB : R.rnd B = B := by rw [hBv, R.idem]
  have hs : |sv - (|L| + |Rr|)| ≤ u * |(|L| + |Rr|)| := by
    rw [hsvv]
    exact R.errSum _ _ (R.float_abs fL) (R.float_abs fR)
  have hBe : |B - (m + e)| ≤ u * |m + e| := by
    rw [hBv]
    exact R.errSum _ _ fm fe
  have cover := bound_covers (diff fa fc ha1v) (diff gb gc hb1v) (diff ga gc ha2v)
    (diff fb fc hb2v) (prod hLv) (prod hRv) hs (prod hmv) (prod hev) hBe
  have cover' := (abs_le.mp cover)
  by_cases hpos : B < R.rnd (L + -Rr)
  · simp only [lt, decide_eq_true_eq, hpos, ↓reduceIte, Option.some.injEq] at h
    subst h
    have : B < L - Rr := by
      by_contra hc
      have := R.mono (not_lt.mp hc)
      rw [fB, ← sub_eq_add_neg] at *
      linarith
    have hdet : 0 < det xa ya xb yb xc yc := by linarith
    simp [orient, sign, hdet]
  · by_cases hneg : R.rnd (L + -Rr) < -B
    · simp only [lt, neg, decide_eq_true_eq, hpos, hneg, ↓reduceIte,
        Option.some.injEq] at h
      subst h
      have : L - Rr < -B := by
        by_contra hc
        have := R.mono (not_lt.mp hc)
        rw [R.odd, fB, ← sub_eq_add_neg] at *
        linarith
      have hdet : det xa ya xb yb xc yc < 0 := by linarith
      have : ¬ 0 < det xa ya xb yb xc yc := not_lt.mpr hdet.le
      simp [orient, sign, hdet, this]
    · simp [lt, neg, hpos, hneg] at h

end Orient2
