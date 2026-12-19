---
title: "Find why a Windows-only file's words go unchecked"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:57:50.635179+01:00"
closed-at: "2026-12-19T23:12:34.600908+01:00"
close-reason: "By design, no defect (stuart-winverify, 2026-12-19): the planted 'code code REASON:STOP' sat before a call that always throws; REASON:STOP ends in throw, so the caller's normal path ends there and is never compared with the signature, and the leftover cell is dropped by catch (docs/forth.md on throw and catch). check.f checks the rest of the file (an extra dup in SEP? after LIBRARY is rejected E-MISMATCH), and hb-build checks every definition for windows-x86-64 too (docs/compilation.md). A plant that tests these checks must sit on a path that returns."
---

check.f --verify-only on a Linux host stops verifying a file at its first LIBRARY line (W-CHECK-DEFERRED 'a stretch or definition deferred to the run is not verified'), so every word after it in a Windows-only file goes unchecked; and hb-build --target windows-x86-64 also accepted a planted stack imbalance ('code code REASON:STOP' in a word of SWAI's swai/src/extract/capture-paths.f, after 'LIBRARY kernel32.dll' at its line 48), rc 0 from both (stuart-cpreason lane, 2026-12-19). SWAI's guard, safety, cad-job, proxy and capture-paths ports all rely on these checks, and swai/AGENTS.md says 'No runtime checks: check statically'. Acceptance: the cause with path:line for each of the two (check.f's deferral and the cross-build's), whether either is by design per docs/, and the fix as a sentence; the fix is a second lane.

## Cause (stuart-winverify, 2026-12-19)

Neither tool skips the file's words: the plant is not an imbalance under
Habu's typing, so both accept it, by design.

- `REASON:STOP ( n -- )` (src/lib/reason.f:212-213) ends in `throw`, which
  is an axiom with CTL-DEAD (src/core/checker.f:26115); a body whose path is
  dead at `;` records CTL-DEAD for its word (src/core/check-walk.f:1749). A
  call of such a word ends the caller's normal path (check-walk.f:594,
  CALL-STEP), and a dead path is never compared with the signature
  (checker.f:30429 CHECK-RETURNS?, used at check-walk.f:1820-1845). So in
  THROW3 the extra `code` under `code REASON:STOP` reaches no return; the
  throw's unwind discards it at the `catch`.
- docs/forth.md:1894-1897: "`throw` consumes the code, records an
  exceptional edge and kills only the current normal path. ... a word whose
  every path throws kills its caller's normal path". forth.md:1900-1901:
  catch's "exceptional path leaves both stacks at the depths its row
  states". forth-card.md:344 and forth.md:2437-2439 reject any token after
  such a call (`E-DEAD-CODE`).
- (a) check.f does not stop at `LIBRARY`: its W-CHECK-DEFERRED says the
  check "leaves to the run what `LIBRARY` reads, and goes on after the
  operands its `parses:` declaration states". The closing line
  "check.f: a stretch or definition deferred to the run is not verified"
  (tools/check-core.f:1107) is printed for any deferral, here LIBRARY's
  operand and Habu's own unicode tables, with status 0.
- (b) hb-build checks every definition with the builder's checker
  (docs/compilation.md:14-17, forth.md:3252), for Windows too.

Evidence, /tmp/stuart-winverify (plant.sh, run-check.sh, run-build.sh,
r/*.f; outputs beside them), with master (`hb` g2) and 92025b87 (`hb2`):
check.f --verify-only --stdin-path on capture-paths.f at SWAI's `habu`
with THROW3's plant: rc 0 for both; with an extra `dup` in SEP? (:110,
after LIBRARY at :48): rc 70, E-MISMATCH at :110:47 for both.
hb-build --target windows-x86-64 of r/w-stop.f (LIBRARY, then
`: T ( n -- ) dup REASON:STOP ;`): rc 0; of r/w-ret.f (LIBRARY, then
`: BAD ( n -- n ) dup dup ;`): rc 70, E-MISMATCH, for both.

Fix: none in Habu; a planted imbalance that tests these checks must be on
a path that returns (as SEP? above), not before a call that always throws.
