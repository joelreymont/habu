import Triangle.Model
import Triangle.Spec

/-!
TRIANGLE:INTERPOLATION-BOUND (src/lib/triangle.f) restated operation for
operation, each Forth word a definition of the same name and the same
order of operands: IN-DOMAIN?, POINT?, TIMES, SIDE2, SIDES, DOT2,
DIAMETRAL, CIRCUM, SMALLEST, ENCLOSE and the word itself, which answers
`none` where it throws FMATH:E-DOMAIN.
-/

namespace Triangle

open Orient2 Orient2.V

/-- triangle.f's RIGHT-WIDE, ACUTE-WIDE and SLACK: 1 + 10u, 1 + 32u, 8 eta. -/
def rightWide : ℚ := 1 + 10 * u
def acuteWide : ℚ := 1 + 32 * u
def slack : ℚ := 8 * eta

theorem rightWide_bits : decode 0x3FF0000000000005 = some rightWide := by
  norm_num [decode, rightWide, u]

theorem acuteWide_bits : decode 0x3FF0000000000010 = some acuteWide := by
  norm_num [decode, acuteWide, u]

set_option exponentiation.threshold 1100 in
theorem slack_bits : decode 8 = some slack := by
  norm_num [decode, slack, eta]

theorem eighth_bits : decode 0x3FC0000000000000 = some (1 / 8) := by
  norm_num [decode]

theorem half_bits : decode 0x3FE0000000000000 = some (1 / 2) := by
  norm_num [decode]

theorem one_bits : decode 0x3FF0000000000000 = some 1 := by
  norm_num [decode]

variable (R : Rounding)

local notation "Rr" => R.toRounding

/-- FMATH:FINITE?: r times 0 is 0. -/
def finite (x : V) : Bool := F.eq (mul Rr x (fin 0)) (fin 0)

def inDomain (au av bu bv cu cv qu qv : V) : Bool :=
  finite R au && finite R av && finite R bu && finite R bv && finite R cu &&
    finite R cv && finite R qu && finite R qv && F.le (fin 0) qu && F.le (fin 0) qv

def point (au av bu bv cu cv qu qv : V) : Bool :=
  (F.eq qu (fin 0) || (F.eq au bu && F.eq bu cu)) &&
    (F.eq qv (fin 0) || (F.eq av bv && F.eq bv cv))

def times (d s : V) : V := if F.eq s (fin 0) then fin 0 else mul Rr d s

def side2 (x0 y0 x1 y1 su sv : V) : V × V :=
  (times R (sub Rr x1 x0) su, times R (sub Rr y1 y0) sv)

def dot2 (x y u' v : V) : V := add Rr (mul Rr x u') (mul Rr y v)

def diametral (l : V) : V := mul Rr (mul Rr l (fin (1 / 8))) (fin rightWide)

def circum (l x y d : V) : V :=
  let k := mul Rr (F.div R d x) (F.div R d y)
  mul Rr (F.div R (mul Rr l (fin (1 / 8))) (F.fmax R (sub Rr (fin 1) k) (fin (1 / 2))))
    (fin acuteWide)

def smallest (l0 l1 l2 da db dc : V) : V :=
  if F.le da (fin 0) then diametral R l1
  else if F.le db (fin 0) then diametral R l2
  else if F.le dc (fin 0) then diametral R l0
  else if F.le l0 l1 && F.le l2 l1 then circum R l1 l2 l0 da
  else if F.le l0 l2 then circum R l2 l0 l1 db
  else circum R l0 l1 l2 dc

def enclose (abu abv bcu bcv cau cav : V) : V :=
  smallest R (dot2 R abu abv abu abv) (dot2 R bcu bcv bcu bcv) (dot2 R cau cav cau cav)
    (neg (dot2 R cau cav abu abv)) (neg (dot2 R abu abv bcu bcv))
    (neg (dot2 R bcu bcv cau cav))

/-- INTERPOLATION-BOUND: `none` for FMATH:E-DOMAIN. -/
def bound (au av bu bv cu cv qu qv : V) : Option V :=
  if !inDomain R au av bu bv cu cv qu qv then none
  else if point au av bu bv cu cv qu qv then some (fin 0)
  else
    let su := F.sqrt R qu
    let sv := F.sqrt R qv
    let ab := side2 R au av bu bv su sv
    let bc := side2 R bu bv cu cv su sv
    let ca := side2 R cu cv au av su sv
    some (add Rr (enclose R ab.1 ab.2 bc.1 bc.2 ca.1 ca.2) (fin slack))

end Triangle
