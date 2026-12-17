import Orient2.Spec

/-!
orient2check FILE: checks the FPU mode line orient2-cases.f wrote, then
compares each case line with the sign of Orient2.det, computed over ℚ from
the inputs' exact binary64 values. A filter answer must be that sign;
ORIENT2's must be that sign, or T when an input is an infinity or a NaN,
and only then. Prints the counts and every disagreement; exits 1 on any, or when the end line orient2-cases.f writes after its last case is missing.
-/

open Orient2

def hexVal (s : String) : Option Nat :=
  s.foldl (fun acc c => acc.bind fun n =>
    if '0' ≤ c ∧ c ≤ '9' then some (16 * n + (c.toNat - '0'.toNat))
    else if 'A' ≤ c ∧ c ≤ 'F' then some (16 * n + (c.toNat - 'A'.toNat + 10))
    else none) (some 0)

structure Tally where
  cases : Nat := 0
  finite : Nat := 0
  collinear : Nat := 0
  decided : Nat := 0
  left : Nat := 0
  thrown : Nat := 0
  wrong : Nat := 0
  mode : Bool := false
  ended : Bool := false

/-- The disagreement on one line, if any. -/
def judge (t : Tally) (words : List String) : Tally × Option String :=
  match words with
  | ["fpu", flush, up, down] =>
    if flush = "0000000000000004" ∧ up = "3FF0000000000001" ∧ down = "BFF0000000000001"
    then ({ t with mode := true }, none)
    else ({ t with wrong := t.wrong + 1 }, some "the FPU flushes subnormals or does not round to nearest")
  | ["end"] => ({ t with ended := true }, none)
  | [w1, w2, w3, w4, w5, w6, f, o] =>
    let coords := [w1, w2, w3, w4, w5, w6].map fun w => (hexVal w).bind decode
    let t := { t with cases := t.cases + 1 }
    let t := if f = "?" then { t with left := t.left + 1 } else { t with decided := t.decided + 1 }
    match coords with
    | [some ax, some ay, some bx, some by_, some cx, some cy] =>
      let want := orient ax ay bx by_ cx cy
      let t := { t with finite := t.finite + 1,
                        collinear := t.collinear + (if want = 0 then 1 else 0) }
      let fOk := f = "?" ∨ (f = "+" ∧ want = 1) ∨ (f = "-" ∧ want = -1)
      let oOk := o = toString want
      if fOk ∧ oOk then (t, none)
      else ({ t with wrong := t.wrong + 1 }, some s!"want {want}")
    | _ =>
      let t := { t with thrown := t.thrown + (if o = "T" then 1 else 0) }
      if f = "?" ∧ o = "T" then (t, none)
      else ({ t with wrong := t.wrong + 1 }, some "want ? T")
  | _ => ({ t with wrong := t.wrong + 1 }, some "malformed")

partial def loop (h : IO.FS.Handle) (t : Tally) (shown : Nat) : IO Tally := do
  let line ← h.getLine
  if line.isEmpty then return t
  let words := (line.trimAsciiEnd.toString.splitOn " ").filter (· ≠ "")
  let (t, bad) := judge t words
  match bad with
  | some why =>
    if shown < 20 then IO.eprintln s!"disagree: {line.trimAsciiEnd.toString}: {why}"
    loop h t (shown + 1)
  | none => loop h t shown

def main (args : List String) : IO UInt32 := do
  let [path] := args | do IO.eprintln "usage: orient2check CASES"; return 2
  let h ← IO.FS.Handle.mk path .read
  let t ← loop h {} 0
  IO.println s!"cases {t.cases} finite {t.finite} collinear {t.collinear} \
    filter-decided {t.decided} filter-left {t.left} thrown {t.thrown} \
    disagreements {t.wrong}"
  unless t.mode do IO.eprintln "no fpu line shows rounding to nearest without flushing"
  unless t.ended do IO.eprintln "no end line: the case run stopped early"
  return (if t.wrong = 0 ∧ t.cases > 0 ∧ t.mode ∧ t.ended then 0 else 1)
