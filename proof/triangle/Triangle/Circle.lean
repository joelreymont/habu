import Mathlib.Algebra.Order.Field.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring
import Triangle.Spec

/-!
`half` is half the squared radius of the smallest circle round the corners:
some centre is within 2 half of every corner (`half_centre`), and no centre
is nearer all three (`half_least`), in every metric diag(qu, qv) with
qu, qv ≥ 0. It follows that half grows with the metric (`half_mono`) and
scales with it (`half_scale`).
-/

namespace Triangle

variable {au av bu bv cu cv qu qv : ℚ}

theorem dist2_nonneg (hu : 0 ≤ qu) (hv : 0 ≤ qv) (xu xv yu yv : ℚ) :
    0 ≤ dist2 qu qv xu xv yu yv := by
  unfold dist2 inner
  have h1 : 0 ≤ qu * (xu - yu) * (xu - yu) := by
    rw [mul_assoc]; exact mul_nonneg hu (mul_self_nonneg _)
  have h2 : 0 ≤ qv * (xv - yv) * (xv - yv) := by
    rw [mul_assoc]; exact mul_nonneg hv (mul_self_nonneg _)
  linarith

/-- The largest squared distance from x to a corner. -/
def far (qu qv au av bu bv cu cv xu xv : ℚ) : ℚ :=
  max (dist2 qu qv xu xv au av) (max (dist2 qu qv xu xv bu bv) (dist2 qu qv xu xv cu cv))

section Corner

/-! In terms of p = b - a, n = c - a: Λ0 = |p|², Λ2 = |n|², D = p·n. -/

variable (qu qv au av bu bv cu cv : ℚ)

local notation "L0" => inner qu qv (bu - au) (bv - av) (bu - au) (bv - av)
local notation "L2" => inner qu qv (cu - au) (cv - av) (cu - au) (cv - av)
local notation "D" => inner qu qv (bu - au) (bv - av) (cu - au) (cv - av)

theorem half_eq : half au av bu bv cu cv qu qv = ofDots D (L0 - D) (L2 - D) := by
  unfold half
  congr 1 <;> unfold inner <;> ring

/-- The squared distance from a + α p + β n to a, b and c. -/
theorem dist_a (α β : ℚ) :
    dist2 qu qv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av)) au av
      = α ^ 2 * L0 + 2 * α * β * D + β ^ 2 * L2 := by
  unfold dist2 inner; ring

theorem dist_b (α β : ℚ) :
    dist2 qu qv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av)) bu bv
      = (α - 1) ^ 2 * L0 + 2 * (α - 1) * β * D + β ^ 2 * L2 := by
  unfold dist2 inner; ring

theorem dist_c (α β : ℚ) :
    dist2 qu qv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av)) cu cv
      = α ^ 2 * L0 + 2 * α * (β - 1) * D + (β - 1) ^ 2 * L2 := by
  unfold dist2 inner; ring

/-- Weights 1 - α - β, α, β on a, b, c: their weighted squared distances
from any x are x's from the weighted centre plus the centre's. -/
theorem parallel (α β xu xv : ℚ) :
    (1 - α - β) * dist2 qu qv xu xv au av + α * dist2 qu qv xu xv bu bv
      + β * dist2 qu qv xu xv cu cv
      = dist2 qu qv xu xv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av))
        + ((1 - α - β) * dist2 qu qv (au + α * (bu - au) + β * (cu - au))
            (av + α * (bv - av) + β * (cv - av)) au av
          + α * dist2 qu qv (au + α * (bu - au) + β * (cu - au))
            (av + α * (bv - av) + β * (cv - av)) bu bv
          + β * dist2 qu qv (au + α * (bu - au) + β * (cu - au))
            (av + α * (bv - av) + β * (cv - av)) cu cv) := by
  unfold dist2 inner; ring

end Corner

theorem dist2_comm (xu xv yu yv : ℚ) : dist2 qu qv xu xv yu yv = dist2 qu qv yu yv xu xv := by
  unfold dist2 inner; ring

/-- The circle round a, b, c whose centre is a + α p + β n, every weight
1 - α - β, α, β at least 0, has the least radius when it passes through
all three at squared radius r. -/
theorem least_of_centre (hu : 0 ≤ qu) (hv : 0 ≤ qv) {α β r : ℚ}
    (hα : 0 ≤ α) (hβ : 0 ≤ β) (hγ : 0 ≤ 1 - α - β)
    (ha : dist2 qu qv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av)) au av = r)
    (hb : dist2 qu qv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av)) bu bv = r)
    (hc : dist2 qu qv (au + α * (bu - au) + β * (cu - au)) (av + α * (bv - av) + β * (cv - av)) cu cv = r)
    (xu xv : ℚ) : r ≤ far qu qv au av bu bv cu cv xu xv := by
  have h := parallel qu qv au av bu bv cu cv α β xu xv
  rw [ha, hb, hc] at h
  have h0 := dist2_nonneg hu hv xu xv (au + α * (bu - au) + β * (cu - au))
    (av + α * (bv - av) + β * (cv - av))
  have fa : dist2 qu qv xu xv au av ≤ far qu qv au av bu bv cu cv xu xv := le_max_left _ _
  have fb : dist2 qu qv xu xv bu bv ≤ far qu qv au av bu bv cu cv xu xv :=
    (le_max_left _ _).trans (le_max_right _ _)
  have fc : dist2 qu qv xu xv cu cv ≤ far qu qv au av bu bv cu cv xu xv :=
    (le_max_right _ _).trans (le_max_right _ _)
  nlinarith [mul_le_mul_of_nonneg_left fa hγ, mul_le_mul_of_nonneg_left fb hα,
    mul_le_mul_of_nonneg_left fc hβ]

/-- In the corner's terms: the centre and the least radius. -/
theorem corner_circle (hu : 0 ≤ qu) (hv : 0 ≤ qv) :
    (∃ xu xv, far qu qv au av bu bv cu cv xu xv ≤ 2 * half au av bu bv cu cv qu qv) ∧
    ∀ xu xv, 2 * half au av bu bv cu cv qu qv ≤ far qu qv au av bu bv cu cv xu xv := by
  set L0 := inner qu qv (bu - au) (bv - av) (bu - au) (bv - av) with hL0
  set L2 := inner qu qv (cu - au) (cv - av) (cu - au) (cv - av) with hL2
  set D := inner qu qv (bu - au) (bv - av) (cu - au) (cv - av) with hD
  have hh := half_eq qu qv au av bu bv cu cv
  rw [← hL0, ← hL2, ← hD] at hh
  have da := dist_a qu qv au av bu bv cu cv
  have db := dist_b qu qv au av bu bv cu cv
  have dc := dist_c qu qv au av bu bv cu cv
  rw [← hL0, ← hL2, ← hD] at da db dc
  have h0 : 0 ≤ L0 := by
    have := dist2_nonneg hu hv bu bv au av; unfold dist2 at this; rw [hL0]; exact this
  have h2 : 0 ≤ L2 := by
    have := dist2_nonneg hu hv cu cv au av; unfold dist2 at this; rw [hL2]; exact this
  have h1 : 0 ≤ L0 + L2 - 2 * D := by
    have := dist2_nonneg hu hv cu cv bu bv
    have e : dist2 qu qv cu cv bu bv = L0 + L2 - 2 * D := by
      rw [hL0, hL2, hD]; unfold dist2 inner; ring
    linarith
  -- The circle through the three corners at weights (1 - α - β, α, β).
  have through : ∀ α β r, 0 ≤ α → 0 ≤ β → 0 ≤ 1 - α - β →
      α ^ 2 * L0 + 2 * α * β * D + β ^ 2 * L2 = r →
      (α - 1) ^ 2 * L0 + 2 * (α - 1) * β * D + β ^ 2 * L2 = r →
      α ^ 2 * L0 + 2 * α * (β - 1) * D + (β - 1) ^ 2 * L2 = r →
      (∃ xu xv, far qu qv au av bu bv cu cv xu xv ≤ r) ∧
      ∀ xu xv, r ≤ far qu qv au av bu bv cu cv xu xv := by
    intro α β r hα hβ hγ ea eb ec
    refine ⟨⟨au + α * (bu - au) + β * (cu - au), av + α * (bv - av) + β * (cv - av), ?_⟩,
      least_of_centre hu hv hα hβ hγ ((da α β).trans ea) ((db α β).trans eb)
      ((dc α β).trans ec)⟩
    unfold far
    rw [da, db, dc, ea, eb, ec]
    simp
  -- A diameter on the side b c, a b or c a, whose far corner is within it.
  have diam : ∀ α β r, 0 ≤ α → 0 ≤ β → 0 ≤ 1 - α - β →
      α ^ 2 * L0 + 2 * α * β * D + β ^ 2 * L2 ≤ r →
      (α - 1) ^ 2 * L0 + 2 * (α - 1) * β * D + β ^ 2 * L2 ≤ r →
      α ^ 2 * L0 + 2 * α * (β - 1) * D + (β - 1) ^ 2 * L2 ≤ r →
      (∀ xu xv, r ≤ far qu qv au av bu bv cu cv xu xv) →
      (∃ xu xv, far qu qv au av bu bv cu cv xu xv ≤ r) ∧
      ∀ xu xv, r ≤ far qu qv au av bu bv cu cv xu xv := by
    intro α β r _ _ _ ea eb ec hl
    refine ⟨⟨au + α * (bu - au) + β * (cu - au), av + α * (bv - av) + β * (cv - av), ?_⟩, hl⟩
    unfold far
    rw [da, db, dc]
    exact max_le ea (max_le eb ec)
  -- The two ends of a diameter: their mean squared distance from any x.
  have ends : ∀ (pu pv ru rv xu xv : ℚ),
      dist2 qu qv xu xv pu pv + dist2 qu qv xu xv ru rv
        = 2 * dist2 qu qv xu xv ((pu + ru) / 2) ((pv + rv) / 2)
          + dist2 qu qv pu pv ru rv / 2 := by
    intro pu pv ru rv xu xv; unfold dist2 inner; ring
  have dbc : dist2 qu qv bu bv cu cv = L0 + L2 - 2 * D := by
    rw [hL0, hL2, hD]; unfold dist2 inner; ring
  have dab : dist2 qu qv au av bu bv = L0 := by rw [hL0]; unfold dist2 inner; ring
  have dca : dist2 qu qv cu cv au av = L2 := by rw [hL2]; unfold dist2 inner; ring
  have fa : ∀ xu xv, dist2 qu qv xu xv au av ≤ far qu qv au av bu bv cu cv xu xv :=
    fun _ _ => le_max_left _ _
  have fb : ∀ xu xv, dist2 qu qv xu xv bu bv ≤ far qu qv au av bu bv cu cv xu xv :=
    fun _ _ => (le_max_left _ _).trans (le_max_right _ _)
  have fc : ∀ xu xv, dist2 qu qv xu xv cu cv ≤ far qu qv au av bu bv cu cv xu xv :=
    fun _ _ => (le_max_right _ _).trans (le_max_right _ _)
  have nn := fun xu xv yu yv => dist2_nonneg hu hv xu xv yu yv
  rw [hh]
  unfold ofDots
  split_ifs with hA hB hC
  · -- Right or obtuse at a: the diameter bc.
    have e : 2 * ((L0 - D + (L2 - D)) / 8) = (L0 + L2 - 2 * D) / 4 := by ring
    rw [e]
    apply diam (1 / 2) (1 / 2) _ (by norm_num) (by norm_num) (by norm_num)
      (by nlinarith) (by nlinarith) (by nlinarith)
    intro xu xv
    have := ends bu bv cu cv xu xv
    rw [dbc] at this
    nlinarith [nn xu xv ((bu + cu) / 2) ((bv + cv) / 2), fb xu xv, fc xu xv]
  · -- At b: the diameter ca.
    have e : 2 * ((L2 - D + D) / 8) = L2 / 4 := by ring
    rw [e]
    apply diam 0 (1 / 2) _ (le_refl _) (by norm_num) (by norm_num)
      (by nlinarith) (by nlinarith) (by nlinarith)
    intro xu xv
    have := ends cu cv au av xu xv
    rw [dca] at this
    nlinarith [nn xu xv ((cu + au) / 2) ((cv + av) / 2), fa xu xv, fc xu xv]
  · -- At c: the diameter ab.
    have e : 2 * ((D + (L0 - D)) / 8) = L0 / 4 := by ring
    rw [e]
    apply diam (1 / 2) 0 _ (by norm_num) (le_refl _) (by norm_num)
      (by nlinarith) (by nlinarith) (by nlinarith)
    intro xu xv
    have := ends au av bu bv xu xv
    rw [dab] at this
    nlinarith [nn xu xv ((au + bu) / 2) ((av + bv) / 2), fa xu xv, fb xu xv]
  · -- Acute: the circumcircle.
    push Not at hA hB hC
    have hB' : 0 < L0 - D := hB
    have hC' : 0 < L2 - D := hC
    set G := D * (L0 - D) + (L0 - D) * (L2 - D) + (L2 - D) * D with hG
    have hGp : 0 < G := by positivity
    have e : 2 * ((D + (L0 - D)) * (L0 - D + (L2 - D)) * (L2 - D + D) / (8 * G))
        = L0 * (L0 + L2 - 2 * D) * L2 / (4 * G) := by
      field_simp; ring
    rw [e]
    have hG' : G = L0 * L2 - D ^ 2 := by rw [hG]; ring
    apply through (L2 * (L0 - D) / (2 * G)) (L0 * (L2 - D) / (2 * G))
    · positivity
    · positivity
    · have : 1 - L2 * (L0 - D) / (2 * G) - L0 * (L2 - D) / (2 * G)
          = (L0 + L2 - 2 * D) * D / (2 * G) := by field_simp; rw [hG']; ring
      rw [this]; positivity
    · field_simp; rw [hG']; ring
    · field_simp; rw [hG']; ring
    · field_simp; rw [hG']; ring

theorem half_centre (hu : 0 ≤ qu) (hv : 0 ≤ qv) :
    ∃ xu xv, far qu qv au av bu bv cu cv xu xv ≤ 2 * half au av bu bv cu cv qu qv :=
  (corner_circle hu hv).1

theorem half_least (hu : 0 ≤ qu) (hv : 0 ≤ qv) (xu xv : ℚ) :
    2 * half au av bu bv cu cv qu qv ≤ far qu qv au av bu bv cu cv xu xv :=
  (corner_circle hu hv).2 xu xv

/-- half grows with the metric. -/
theorem half_mono {qu' qv' : ℚ} (hu : 0 ≤ qu) (hv : 0 ≤ qv) (hu' : qu ≤ qu') (hv' : qv ≤ qv') :
    half au av bu bv cu cv qu qv ≤ half au av bu bv cu cv qu' qv' := by
  obtain ⟨xu, xv, hx⟩ := half_centre (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu)
    (cv := cv) (hu.trans hu') (hv.trans hv')
  have hl := half_least (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu) (cv := cv)
    hu hv xu xv
  have mono : ∀ yu yv, dist2 qu qv xu xv yu yv ≤ dist2 qu' qv' xu xv yu yv := by
    intro yu yv; unfold dist2 inner
    nlinarith [mul_self_nonneg (xu - yu), mul_self_nonneg (xv - yv)]
  have : far qu qv au av bu bv cu cv xu xv ≤ far qu' qv' au av bu bv cu cv xu xv := by
    unfold far
    exact max_le_max (mono _ _) (max_le_max (mono _ _) (mono _ _))
  linarith

/-- half scales with the metric. -/
theorem half_scale {k : ℚ} (hk : 0 < k) (hu : 0 ≤ qu) (hv : 0 ≤ qv) :
    half au av bu bv cu cv (k * qu) (k * qv) = k * half au av bu bv cu cv qu qv := by
  have scale : ∀ xu xv, far (k * qu) (k * qv) au av bu bv cu cv xu xv
      = k * far qu qv au av bu bv cu cv xu xv := by
    intro xu xv
    have e : ∀ yu yv, dist2 (k * qu) (k * qv) xu xv yu yv = k * dist2 qu qv xu xv yu yv := by
      intro yu yv; unfold dist2 inner; ring
    unfold far
    rw [e, e, e, mul_max_of_nonneg _ _ hk.le, mul_max_of_nonneg _ _ hk.le]
  have hku := mul_nonneg hk.le hu
  have hkv := mul_nonneg hk.le hv
  obtain ⟨xu, xv, hx⟩ := half_centre (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu)
    (cv := cv) hu hv
  obtain ⟨yu, yv, hy⟩ := half_centre (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu)
    (cv := cv) hku hkv
  have l1 := half_least (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu) (cv := cv)
    hku hkv xu xv
  have l2 := half_least (au := au) (av := av) (bu := bu) (bv := bv) (cu := cu) (cv := cv)
    hu hv yu yv
  rw [scale] at l1 hy
  have : k * (2 * half au av bu bv cu cv qu qv) ≤ k * far qu qv au av bu bv cu cv yu yv :=
    mul_le_mul_of_nonneg_left l2 hk.le
  have : k * far qu qv au av bu bv cu cv xu xv ≤ k * (2 * half au av bu bv cu cv qu qv) :=
    mul_le_mul_of_nonneg_left hx hk.le
  nlinarith

end Triangle
