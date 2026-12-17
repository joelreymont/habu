import Orient2.Spec
import Orient2.Model
import Orient2.Filter

/-! The proof rests on Lean's standard axioms only: a `sorry` or a `native_decide` adds one and fails the build. -/
/-- info: 'Orient2.filter_sound' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Orient2.filter_sound

/-- info: 'Orient2.A_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Orient2.A_bits

/-- info: 'Orient2.eta_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Orient2.eta_bits

/-- info: 'Orient2.four_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Orient2.four_bits
