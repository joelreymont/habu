/-!
ORIENT2's specification. A finite binary64 value is a rational, so the real
determinant of binary64 inputs is the rational one computed here. This file
uses only Lean's core, so that the checker built from it links no Mathlib.
-/

namespace Orient2

/-- (ax - cx)(by - cy) - (ay - cy)(bx - cx). -/
def det (ax ay bx by_ cx cy : Rat) : Rat :=
  (ax - cx) * (by_ - cy) - (ay - cy) * (bx - cx)

def sign (q : Rat) : Int :=
  if 0 < q then 1 else if q < 0 then -1 else 0

/-- 1 when a, b, c turn counterclockwise, -1 clockwise, 0 when collinear. -/
def orient (ax ay bx by_ cx cy : Rat) : Int :=
  sign (det ax ay bx by_ cx cy)

/-- The value of a binary64 bit pattern, sig 2^(field - 1075) with a
subnormal's field read as 1; none for an infinity or a NaN. -/
def decode (bits : Nat) : Option Rat :=
  let neg : Bool := (bits / 2 ^ 63) % 2 = 1
  let field : Nat := (bits / 2 ^ 52) % 2 ^ 11
  let frac : Nat := bits % 2 ^ 52
  if field = 2047 then none
  else
    let sig : Nat := if field = 0 then frac else frac + 2 ^ 52
    let exp : Nat := if field = 0 then 1 else field
    let mag : Rat :=
      if 1075 ≤ exp then ((sig * 2 ^ (exp - 1075) : Nat) : Rat)
      else (sig : Rat) / ((2 ^ (1075 - exp) : Nat) : Rat)
    some (if neg then -mag else mag)

end Orient2
