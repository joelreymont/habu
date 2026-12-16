---
title: "Tell a top-level step's cells past its copies"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T11:05:35.906941+01:00"
---

Problem: STEP-TELL (src/core/check-walk.f near :3641-3654) works out the cells a top-level step took and left by meeting its rows, so after a fact-only copy (WIN-STEP's or a cut's ROW-CUT-PROOF) every cell counts; under hb --check, VERDICT (src/habu/check-run.f near :391) then answers UNKNOWN from a cell below the call's inputs and STAND-IN (src/habu/interpreter.f near :705-707) replaces every cell. Probe /tmp/jb-popprobe/f4.f: master stops at MK-UNDER because it takes a value that is not known, from N's cell below its inputs, where the earlier word that did not run is the cause. Acceptance: STEP-ASK and STEP-TELL take the counts from the call record of dot habu-keep-a-call-f6be1558's fix (design /tmp/jerry-bugs/popped-design-result.md, Lane 2), with f4.f as a check-run test that fails on master; every difference among the 9351 programs shown to be the fix; the Zen load no slower. Depends: habu-keep-a-call-f6be1558.
