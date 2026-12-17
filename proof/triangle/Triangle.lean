import Triangle.Spec
import Triangle.Model
import Triangle.Word
import Triangle.Circle
import Triangle.Error
import Triangle.Geom
import Triangle.Branch
import Triangle.Eval
import Triangle.Bound

/-! The proof rests on Lean's standard axioms only: a `sorry` or a `native_decide` adds one and fails the build. -/
/-- info: 'Triangle.bound_spec' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.bound_spec

/-- info: 'Triangle.bound_none_iff' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.bound_none_iff

/-- info: 'Triangle.inDomain_iff' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.inDomain_iff

/-- info: 'Triangle.half_centre' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.half_centre

/-- info: 'Triangle.half_least' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.half_least

/-- info: 'Triangle.exact' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.exact

/-- info: 'Triangle.rightWide_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.rightWide_bits

/-- info: 'Triangle.acuteWide_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.acuteWide_bits

/-- info: 'Triangle.slack_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.slack_bits

/-- info: 'Triangle.eighth_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.eighth_bits

/-- info: 'Triangle.half_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.half_bits

/-- info: 'Triangle.one_bits' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms Triangle.one_bits
