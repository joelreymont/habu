import Triangle.Word

/-!
Rounding errors of the word's parts, squared sides and dots, while each
weighted side's square is 2^-1001 to 2^1001: the squares within
(6 + 1/256) u of the exact ones, relative, and each dot within
(6 + 1/256) u √(|p|² |n|²) of the exact one, stated squared.
-/

namespace Triangle

open Orient2

/-- The range of the scaled sides' squares. -/
def lo : ℚ := 1 / 2 ^ 1001
def hi : ℚ := 2 ^ 1001

/-- The error bounds: a part's relative error (1 + u)² - 1, and the squares'
and dots'. -/
def gam : ℚ := 2 * u + u ^ 2
def epsL : ℚ := 6 * u + u / 256

theorem u_pos : 0 < u := by norm_num [u]
theorem u_small : u ≤ 1 / 2 ^ 53 := by norm_num [u]
theorem eta_nn : 0 ≤ eta := by unfold eta; positivity
theorem lo_pos : 0 < lo := by unfold lo; positivity

set_option exponentiation.threshold 1100 in
/-- eta is negligible beside the least square: 2^-1074 against 2^-1001. -/
theorem eta_lo : eta ≤ lo * (u / 2 ^ 19) := by
  unfold eta lo u; norm_num

theorem gam_nn : 0 ≤ gam := by unfold gam; have := u_pos; positivity

/-- |x² - X²| for a part within γ|X| + τ of X. -/
theorem sq_close {x X γ τ : ℚ} (hγ : 0 ≤ γ) (hτ : 0 ≤ τ) (h : |x - X| ≤ γ * |X| + τ) :
    |x * x - X * X| ≤ (2 * γ + γ ^ 2) * (X * X) + 2 * (1 + γ) * τ * |X| + τ ^ 2 := by
  have e : x * x - X * X = (x - X) * (x - X) + 2 * X * (x - X) := by ring
  rw [e]
  have h0 := abs_nonneg (x - X)
  have hX := abs_nonneg X
  calc |(x - X) * (x - X) + 2 * X * (x - X)|
      ≤ |x - X| * |x - X| + 2 * |X| * |x - X| := by
        refine (abs_add_le _ _).trans ?_
        rw [abs_mul, abs_mul, abs_mul, abs_two]
    _ ≤ (γ * |X| + τ) * (γ * |X| + τ) + 2 * |X| * (γ * |X| + τ) := by
        have p1 := mul_le_mul h h h0 (by positivity)
        have p2 := mul_le_mul_of_nonneg_left h (by positivity : (0 : ℚ) ≤ 2 * |X|)
        linarith
    _ = (2 * γ + γ ^ 2) * (|X| * |X|) + 2 * (1 + γ) * τ * |X| + τ ^ 2 := by ring
    _ = (2 * γ + γ ^ 2) * (X * X) + 2 * (1 + γ) * τ * |X| + τ ^ 2 := by
        rw [abs_mul_abs_self]

/-- |xy - XY| for parts within γ|X| + τ and γ|Y| + τ. -/
theorem mul_close {x X y Y γ τ : ℚ} (hγ : 0 ≤ γ) (hτ : 0 ≤ τ) (hx : |x - X| ≤ γ * |X| + τ)
    (hy : |y - Y| ≤ γ * |Y| + τ) :
    |x * y - X * Y| ≤ (2 * γ + γ ^ 2) * |X * Y| + (1 + γ) * τ * (|X| + |Y|) + τ ^ 2 := by
  have e : x * y - X * Y = (x - X) * (y - Y) + X * (y - Y) + Y * (x - X) := by ring
  rw [e]
  have h0 := abs_nonneg (x - X)
  have h1 := abs_nonneg (y - Y)
  have hX := abs_nonneg X
  have hY := abs_nonneg Y
  calc |(x - X) * (y - Y) + X * (y - Y) + Y * (x - X)|
      ≤ |x - X| * |y - Y| + |X| * |y - Y| + |Y| * |x - X| := by
        have t1 := abs_add_le ((x - X) * (y - Y) + X * (y - Y)) (Y * (x - X))
        have t2 := abs_add_le ((x - X) * (y - Y)) (X * (y - Y))
        simp only [abs_mul] at t1 t2
        linarith
    _ ≤ (γ * |X| + τ) * (γ * |Y| + τ) + |X| * (γ * |Y| + τ) + |Y| * (γ * |X| + τ) := by
        have p1 := mul_le_mul hx hy h1 (by positivity)
        have p2 := mul_le_mul_of_nonneg_left hy hX
        have p3 := mul_le_mul_of_nonneg_left hx hY
        linarith
    _ = (2 * γ + γ ^ 2) * (|X| * |Y|) + (1 + γ) * τ * (|X| + |Y|) + τ ^ 2 := by ring
    _ = (2 * γ + γ ^ 2) * |X * Y| + (1 + γ) * τ * (|X| + |Y|) + τ ^ 2 := by rw [abs_mul]

/-- τ |X| is at most θ X² / 2 + τ² / (2θ). -/
theorem amgm {X τ θ : ℚ} (hθ : 0 < θ) : τ * |X| ≤ θ * (X * X) / 2 + τ ^ 2 / (2 * θ) := by
  have h := sq_nonneg (θ * |X| - τ)
  have e : X * X = |X| * |X| := (abs_mul_abs_self X).symm
  rw [e]
  rw [div_add_div _ _ (by norm_num : (2 : ℚ) ≠ 0) (by positivity), le_div_iff₀ (by positivity)]
  nlinarith

variable (R : Rounding)

/-- A rounding errs by at most u |x| + eta / 2. -/
theorem rnd_close (x : ℚ) : |R.rnd x - x| ≤ u * |x| + eta / 2 := R.err x

/-- A sum of two values errs by at most u |a + b|. -/
theorem sum_close {a b : ℚ} (ha : R.rnd a = a) (hb : R.rnd b = b) :
    |R.rnd (a + b) - (a + b)| ≤ u * |a + b| := R.errSum a b ha hb

/-- A squared side: rnd (rnd (x²) + rnd (y²)). -/
def sqSide (x y : ℚ) : ℚ := R.rnd (R.rnd (x * x) + R.rnd (y * y))

/-- A dot, negated as ENCLOSE does: -rnd (rnd (x0 x1) + rnd (y0 y1)). -/
def dotNeg (x0 y0 x1 y1 : ℚ) : ℚ := -R.rnd (R.rnd (x0 * x1) + R.rnd (y0 * y1))

/-- A rounded product or square near P: within (1 + u) e + u |P| + eta / 2. -/
theorem rnd_near {p P e : ℚ} (h : |p - P| ≤ e) :
    |R.rnd p - P| ≤ u * |P| + (1 + u) * e + eta / 2 := by
  have h1 := rnd_close R p
  have h2 : |p| ≤ |P| + e := by
    have := abs_sub_abs_le_abs_sub p P; linarith
  have hu := u_pos
  calc |R.rnd p - P| = |(R.rnd p - p) + (p - P)| := by ring_nf
    _ ≤ |R.rnd p - p| + |p - P| := abs_add_le _ _
    _ ≤ u * |p| + eta / 2 + e := by linarith
    _ ≤ u * (|P| + e) + eta / 2 + e := by gcongr
    _ = u * |P| + (1 + u) * e + eta / 2 := by ring

/-- The rounded sum of two values near A and B: within
u (|A| + |B|) + (1 + u)(ea + eb). -/
theorem sum_near {a b A B ea eb : ℚ} (ha : R.rnd a = a) (hb : R.rnd b = b)
    (h1 : |a - A| ≤ ea) (h2 : |b - B| ≤ eb) :
    |R.rnd (a + b) - (A + B)| ≤ u * (|A| + |B|) + (1 + u) * (ea + eb) := by
  have hs := sum_close R ha hb
  have hu := u_pos
  have e2 : |a + b - (A + B)| ≤ ea + eb := by
    have e : a + b - (A + B) = (a - A) + (b - B) := by ring
    rw [e]; exact (abs_add_le _ _).trans (add_le_add h1 h2)
  have hab : |a + b| ≤ |A| + |B| + (ea + eb) := by
    have := abs_add_le A B
    have := abs_sub_abs_le_abs_sub (a + b) (A + B)
    linarith
  calc |R.rnd (a + b) - (A + B)| = |(R.rnd (a + b) - (a + b)) + (a + b - (A + B))| := by ring_nf
    _ ≤ |R.rnd (a + b) - (a + b)| + |a + b - (A + B)| := abs_add_le _ _
    _ ≤ u * |a + b| + (ea + eb) := add_le_add hs e2
    _ ≤ u * (|A| + |B| + (ea + eb)) + (ea + eb) := by gcongr
    _ = u * (|A| + |B|) + (1 + u) * (ea + eb) := by ring

end Triangle

namespace Triangle

open Orient2

variable (R : Rounding)

theorem u_val' : u = 1 / 9007199254740992 := by norm_num [u]

theorem eta_sq : eta ^ 2 ≤ eta * (u / 2 ^ 60) := by
  have h := eta_lo
  have h0 := eta_nn
  have hl : lo ≤ 1 / 2 ^ 41 := by
    unfold lo; apply one_div_le_one_div_of_le (by positivity)
    exact pow_le_pow_right₀ (by norm_num) (by norm_num)
  have hu := u_pos
  have : eta ≤ u / 2 ^ 60 := by
    rw [u_val'] at h ⊢; nlinarith
  nlinarith

/-- A part within gam |X| + eta / 2 of X. -/
def Near (x X : ℚ) : Prop := |x - X| ≤ gam * |X| + eta / 2

/-- A squared side from parts near X, Y: within epsL (X² + Y²), when that
is at least lo. -/
theorem sqSide_close {x y X Y : ℚ} (hx : Near x X) (hy : Near y Y)
    (hl : lo ≤ X * X + Y * Y) :
    |sqSide R x y - (X * X + Y * Y)| ≤ epsL * (X * X + Y * Y) := by
  have ht : (0 : ℚ) ≤ eta / 2 := by have := eta_nn; positivity
  have ex := sq_close gam_nn ht hx
  have ey := sq_close gam_nn ht hy
  have rx := rnd_near R ex
  have ry := rnd_near R ey
  have s := sum_near R (R.idem _) (R.idem _) rx ry
  unfold sqSide
  have θ : (0 : ℚ) < u / 2 ^ 12 := by have := u_pos; positivity
  have ax := amgm (X := X) (τ := eta / 2) θ
  have ay := amgm (X := Y) (τ := eta / 2) θ
  simp only [abs_mul_self] at s
  have hX := mul_self_nonneg X
  have hY := mul_self_nonneg Y
  have hXa := abs_nonneg X
  have hYa := abs_nonneg Y
  have e1 := eta_lo
  have e2 := eta_sq
  have e0 := eta_nn
  refine s.trans ?_
  have hθ : u / 2 ^ 12 = 1 / 9007199254740992 / 4096 := by rw [u_val']; norm_num
  rw [hθ] at ax ay
  unfold epsL
  unfold gam at s ⊢
  rw [u_val'] at e1 e2 ⊢
  ring_nf at ax ay e1 e2 hl ⊢
  linarith

/-- Cauchy–Schwarz for the dot's two products. -/
theorem cs (a b c d : ℚ) : (|a| * |b| + |c| * |d|) ^ 2 ≤ (a * a + c * c) * (b * b + d * d) := by
  have h := sq_nonneg (|a| * |d| - |c| * |b|)
  have ea : a * a = |a| * |a| := (abs_mul_abs_self a).symm
  have eb : b * b = |b| * |b| := (abs_mul_abs_self b).symm
  have ec : c * c = |c| * |c| := (abs_mul_abs_self c).symm
  have ed : d * d = |d| * |d| := (abs_mul_abs_self d).symm
  rw [ea, eb, ec, ed]
  nlinarith

theorem four_sq (a b c d : ℚ) : (|a| + |b| + |c| + |d|) ^ 2 ≤ 4 * (a * a + b * b + c * c + d * d) := by
  have ea : a * a = |a| * |a| := (abs_mul_abs_self a).symm
  have eb : b * b = |b| * |b| := (abs_mul_abs_self b).symm
  have ec : c * c = |c| * |c| := (abs_mul_abs_self c).symm
  have ed : d * d = |d| * |d| := (abs_mul_abs_self d).symm
  rw [ea, eb, ec, ed]
  nlinarith [sq_nonneg (|a| - |b|), sq_nonneg (|a| - |c|), sq_nonneg (|a| - |d|),
    sq_nonneg (|b| - |c|), sq_nonneg (|b| - |d|), sq_nonneg (|c| - |d|)]

theorem sq_split {A B θ : ℚ} (hθ : 0 < θ) : (A + B) ^ 2 ≤ (1 + θ) * A ^ 2 + (1 + 1 / θ) * B ^ 2 := by
  have h := sq_nonneg (θ * A - B)
  have e : (1 + θ) * A ^ 2 + (1 + 1 / θ) * B ^ 2 - (A + B) ^ 2 = (θ * A - B) ^ 2 / θ := by
    field_simp; ring
  have : 0 ≤ (θ * A - B) ^ 2 / θ := by positivity
  linarith

/-- A dot from parts near X0 Y0 (side p) and X2 Y2 (side n), negated: within
epsL √(|p|² |n|²) of -(X2 X0 + Y2 Y0), squared. -/
theorem dot_close {x0 y0 x2 y2 X0 Y0 X2 Y2 : ℚ} (hx0 : Near x0 X0) (hy0 : Near y0 Y0)
    (hx2 : Near x2 X2) (hy2 : Near y2 Y2) (h0 : lo ≤ X0 * X0 + Y0 * Y0)
    (h2 : lo ≤ X2 * X2 + Y2 * Y2) :
    (dotNeg R x2 y2 x0 y0 - -(X2 * X0 + Y2 * Y0)) ^ 2
      ≤ epsL ^ 2 * ((X0 * X0 + Y0 * Y0) * (X2 * X2 + Y2 * Y2)) := by
  have ht : (0 : ℚ) ≤ eta / 2 := by have := eta_nn; positivity
  have mu := mul_close gam_nn ht hx2 hx0
  have mv := mul_close gam_nn ht hy2 hy0
  have ru := rnd_near R mu
  have rv := rnd_near R mv
  have s := sum_near R (R.idem _) (R.idem _) ru rv
  have e : dotNeg R x2 y2 x0 y0 - -(X2 * X0 + Y2 * Y0)
      = -(R.rnd (R.rnd (x2 * x0) + R.rnd (y2 * y0)) - (X2 * X0 + Y2 * Y0)) := by
    unfold dotNeg; ring
  rw [e, neg_sq]
  set S := |X2| * |X0| + |Y2| * |Y0| with hS
  set T := |X2| + |X0| + |Y2| + |Y0| with hT
  set E := |R.rnd (R.rnd (x2 * x0) + R.rnd (y2 * y0)) - (X2 * X0 + Y2 * Y0)| with hE
  simp only [abs_mul] at s
  have hlin : E ≤ (6 * u + 16 * u ^ 2) * S + 2 * (eta * T) + 2 * eta := by
    refine s.trans ?_
    have e0 := eta_nn
    have hS0 : 0 ≤ S := by positivity
    have hT0 : 0 ≤ T := by positivity
    have e2 := eta_sq
    have hu := u_pos
    unfold gam
    rw [u_val'] at e2 ⊢
    have pX2 := abs_nonneg X2
    have pX0 := abs_nonneg X0
    have pY2 := abs_nonneg Y2
    have pY0 := abs_nonneg Y0
    have q1 : 0 ≤ eta * |X2| := by positivity
    have q2 : 0 ≤ eta * |X0| := by positivity
    have q3 : 0 ≤ eta * |Y2| := by positivity
    have q4 : 0 ≤ eta * |Y0| := by positivity
    have q5 : 0 ≤ |X2| * |X0| := by positivity
    have q6 : 0 ≤ |Y2| * |Y0| := by positivity
    rw [hS, hT]
    ring_nf at e2 ⊢
    linarith
  have hE0 : 0 ≤ E := abs_nonneg _
  have hS2 := cs X2 X0 Y2 Y0
  have hT2 := four_sq X2 X0 Y2 Y0
  rw [← hS] at hS2
  rw [← hT] at hT2
  have hB : (2 * (eta * T) + 2 * eta) ^ 2 ≤ 8 * eta ^ 2 * T ^ 2 + 8 * eta ^ 2 := by
    nlinarith [sq_nonneg (eta * T - eta)]
  have θ : (0 : ℚ) < 1 / 1024 := by norm_num
  have sp := sq_split (A := (6 * u + 16 * u ^ 2) * S) (B := 2 * (eta * T) + 2 * eta) θ
  have hE2 : E ^ 2 ≤ ((6 * u + 16 * u ^ 2) * S + (2 * (eta * T) + 2 * eta)) ^ 2 := by
    have : 0 ≤ (6 * u + 16 * u ^ 2) * S + (2 * (eta * T) + 2 * eta) := by
      have := u_pos; have := eta_nn; positivity
    exact pow_le_pow_left₀ hE0 (by linarith) 2
  -- eta² against the product of the squares.
  set L0 := X0 * X0 + Y0 * Y0
  set L2 := X2 * X2 + Y2 * Y2
  set k := u / 2 ^ 19 with hk
  have hk0 : 0 ≤ k := by have := u_pos; positivity
  have hlo := lo_pos
  have hl1 : lo ≤ 1 := by unfold lo; rw [div_le_one (by positivity)]; exact one_le_pow₀ (by norm_num)
  have hL0 : 0 ≤ L0 := le_trans hlo.le h0
  have hL2 : 0 ≤ L2 := le_trans hlo.le h2
  have lol : lo ^ 2 ≤ lo := pow_le_of_le_one hlo.le hl1 (by norm_num)
  have k2 : eta ^ 2 ≤ lo ^ 2 * k ^ 2 := by
    have := pow_le_pow_left₀ eta_nn eta_lo 2; rwa [mul_pow] at this
  have lo2 : lo ^ 2 ≤ L0 * L2 := by
    have := mul_le_mul h0 h2 hlo.le hL0; rw [← sq] at this; exact this
  have loL0 : lo ^ 2 * L0 ≤ L0 * L2 := by
    have b := mul_le_mul_of_nonneg_right lol hL0
    have c := mul_le_mul_of_nonneg_right h2 hL0
    linarith
  have loL2 : lo ^ 2 * L2 ≤ L0 * L2 := by
    have b := mul_le_mul_of_nonneg_right lol hL2
    have c := mul_le_mul_of_nonneg_right h0 hL2
    linarith
  set P0 := L0 * L2 with hP0
  have hP : 0 ≤ k ^ 2 * P0 := by positivity
  have ee : eta ^ 2 * (L0 + L2) ≤ 2 * (k ^ 2 * P0) := by
    have a := mul_le_mul_of_nonneg_right k2 (by positivity : 0 ≤ L0 + L2)
    have b := mul_le_mul_of_nonneg_left loL0 (sq_nonneg k)
    have c := mul_le_mul_of_nonneg_left loL2 (sq_nonneg k)
    have e : lo ^ 2 * k ^ 2 * (L0 + L2) = k ^ 2 * (lo ^ 2 * L0) + k ^ 2 * (lo ^ 2 * L2) := by ring
    linarith
  have ee2 : eta ^ 2 ≤ k ^ 2 * P0 := by
    have := mul_le_mul_of_nonneg_left lo2 (sq_nonneg k)
    have e : lo ^ 2 * k ^ 2 = k ^ 2 * lo ^ 2 := by ring
    linarith
  have hS2' : S ^ 2 ≤ P0 := by rw [hP0, mul_comm]; exact hS2
  have hA2 : ((6 * u + 16 * u ^ 2) * S) ^ 2 ≤ (6 * u + 16 * u ^ 2) ^ 2 * P0 := by
    rw [mul_pow]; exact mul_le_mul_of_nonneg_left hS2' (sq_nonneg _)
  have hB2 : (2 * (eta * T) + 2 * eta) ^ 2 ≤ 80 * (k ^ 2 * P0) := by
    have t := mul_le_mul_of_nonneg_left hT2 (by positivity : (0 : ℚ) ≤ 8 * eta ^ 2)
    have e : 8 * eta ^ 2 * (4 * (X2 * X2 + X0 * X0 + Y2 * Y2 + Y0 * Y0))
        = 32 * (eta ^ 2 * (L0 + L2)) := by ring
    rw [e] at t
    linarith
  have hc : (1 + 1 / 1024) * (6 * u + 16 * u ^ 2) ^ 2 + (1 + 1 / (1 / 1024)) * (80 * k ^ 2)
      ≤ epsL ^ 2 := by
    rw [hk]; unfold epsL; rw [u_val']; norm_num
  rw [← sq_abs, ← hE]
  calc E ^ 2 ≤ ((6 * u + 16 * u ^ 2) * S + (2 * (eta * T) + 2 * eta)) ^ 2 := hE2
    _ ≤ (1 + 1 / 1024) * ((6 * u + 16 * u ^ 2) * S) ^ 2
        + (1 + 1 / (1 / 1024)) * (2 * (eta * T) + 2 * eta) ^ 2 := sp
    _ ≤ (1 + 1 / 1024) * ((6 * u + 16 * u ^ 2) ^ 2 * P0)
        + (1 + 1 / (1 / 1024)) * (80 * (k ^ 2 * P0)) :=
        add_le_add (mul_le_mul_of_nonneg_left hA2 (by norm_num))
          (mul_le_mul_of_nonneg_left hB2 (by norm_num))
    _ = ((1 + 1 / 1024) * (6 * u + 16 * u ^ 2) ^ 2 + (1 + 1 / (1 / 1024)) * (80 * k ^ 2)) * P0 := by
        ring
    _ ≤ epsL ^ 2 * P0 := mul_le_mul_of_nonneg_right hc (by positivity)
