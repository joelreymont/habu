import Triangle.Spec

/-!
trianglecheck FILE: checks the FPU mode line triangle-cases.f wrote, then
compares each case line with Triangle.half, computed over ℚ from the inputs'
exact binary64 values. With every input finite and both weights at least 0
the answer must be +∞ or a finite value at least half (sound); and where each
weighted side is 2^-500 to 2^500 long and no coordinate difference along an
axis of weight above 0 overflows, finite and at most half (1 + 2^-47)
(tight). With an input infinite or NaN, or a weight below 0, the word must
throw (T). Prints the counts, the least and greatest excess over half in
units of u = 2^-53 on the tight cases, and every disagreement; exits 1 on
any, or when the end line triangle-cases.f writes after its last case is
missing.
-/

open Orient2 Triangle

def hexVal (s : String) : Option Nat :=
  s.foldl (fun acc c => acc.bind fun n =>
    if '0' ≤ c ∧ c ≤ '9' then some (16 * n + (c.toNat - '0'.toNat))
    else if 'A' ≤ c ∧ c ≤ 'F' then some (16 * n + (c.toNat - 'A'.toNat + 10))
    else none) (some 0)

/-- 2^n as a rational, n of either sign. -/
def pow2 (n : Int) : Rat :=
  if 0 ≤ n then ((2 ^ n.toNat : Nat) : Rat) else 1 / ((2 ^ (-n).toNat : Nat) : Rat)

/-- The least magnitude that rounds to an infinity: (2 - 2^-53) 2^1023. -/
def omega : Rat := pow2 1024 - pow2 970

def u : Rat := pow2 (-53)

structure Tally where
  cases : Nat := 0
  thrown : Nat := 0
  infinite : Nat := 0
  tight : Nat := 0
  least : Option Rat := none
  most : Option Rat := none
  wrong : Nat := 0
  mode : Bool := false
  ended : Bool := false

/-- Whether every weighted side is 2^-500 to 2^500 long and no coordinate
difference along an axis of weight above 0 reaches omega: the theorem's
range. -/
def inRange (au av bu bv cu cv qu qv : Rat) : Bool :=
  let sides := [dist2 qu qv bu bv au av, dist2 qu qv cu cv bu bv, dist2 qu qv au av cu cv]
  let sized := sides.all fun s => pow2 (-1000) ≤ s ∧ s ≤ pow2 1000
  let diffs := [(qu, bu - au), (qu, cu - bu), (qu, au - cu),
                (qv, bv - av), (qv, cv - bv), (qv, av - cv)]
  let fits := diffs.all fun (q, d) => q = 0 ∨ (if d < 0 then -d else d) < omega
  sized ∧ fits

def minO (a : Option Rat) (b : Rat) : Rat := match a with | some x => min x b | none => b
def maxO (a : Option Rat) (b : Rat) : Rat := match a with | some x => max x b | none => b

/-- The disagreement on one line, if any. -/
def judge (t : Tally) (words : List String) : Tally × Option String :=
  match words with
  | ["fpu", flush, up, down] =>
    if flush = "0000000000000004" ∧ up = "3FF0000000000001" ∧ down = "BFF0000000000001"
    then ({ t with mode := true }, none)
    else ({ t with wrong := t.wrong + 1 }, some "the FPU flushes subnormals or does not round to nearest")
  | ["end"] => ({ t with ended := true }, none)
  | [w1, w2, w3, w4, w5, w6, w7, w8, ans] =>
    let ins := [w1, w2, w3, w4, w5, w6, w7, w8].map fun w => (hexVal w).bind decode
    let t := { t with cases := t.cases + 1 }
    match ins with
    | [some au, some av, some bu, some bv, some cu, some cv, some qu, some qv] =>
      if qu < 0 ∨ qv < 0 then
        if ans = "T" then ({ t with thrown := t.thrown + 1 }, none)
        else ({ t with wrong := t.wrong + 1 }, some "a weight below 0: want T")
      else
        let want := half au av bu bv cu cv qu qv
        let tight := inRange au av bu bv cu cv qu qv
        match hexVal ans with
        | none => ({ t with wrong := t.wrong + 1 }, some s!"want a value at least {want}")
        | some bits =>
          if bits = 0x7FF0000000000000 then
            let t := { t with infinite := t.infinite + 1 }
            if tight then ({ t with wrong := t.wrong + 1 }, some "+inf in the tight range")
            else (t, none)
          else match decode bits with
          | none => ({ t with wrong := t.wrong + 1 }, some "a NaN or -inf")
          | some got =>
            if got < want then ({ t with wrong := t.wrong + 1 }, some s!"below {want}")
            else if tight then
              let t := { t with tight := t.tight + 1,
                                least := some (minO t.least ((got - want) / (want * u))),
                                most := some (maxO t.most ((got - want) / (want * u))) }
              if want * (1 + pow2 (-47)) < got then
                ({ t with wrong := t.wrong + 1 }, some s!"above {want} (1 + 2^-47)")
              else (t, none)
            else (t, none)
    | _ =>
      if ans = "T" then ({ t with thrown := t.thrown + 1 }, none)
      else ({ t with wrong := t.wrong + 1 }, some "an input infinite or NaN: want T")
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

/-- A nonnegative rational to two decimals. -/
def show2 (q : Rat) : String :=
  let c := (q * 100).floor
  s!"{c / 100}.{if c % 100 < 10 then "0" else ""}{c % 100}"

def main (args : List String) : IO UInt32 := do
  let [path] := args | do IO.eprintln "usage: trianglecheck CASES"; return 2
  let h ← IO.FS.Handle.mk path .read
  let t ← loop h {} 0
  let span := match t.least, t.most with
    | some a, some b => s!"excess {show2 a}u to {show2 b}u"
    | _, _ => "excess none"
  IO.println s!"cases {t.cases} thrown {t.thrown} infinite {t.infinite} \
    tight {t.tight} {span} disagreements {t.wrong}"
  unless t.mode do IO.eprintln "no fpu line shows rounding to nearest without flushing"
  unless t.ended do IO.eprintln "no end line: the case run stopped early"
  return (if t.wrong = 0 ∧ t.cases > 0 ∧ t.mode ∧ t.ended then 0 else 1)
