---
title: "Keep a call's popped cell count in its step"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T09:18:32.932544+01:00"
---

Problem: after ROW-CUT-KEEP (src/core/checker.f near :11505-11512, via ROW-CUT-PROOF and ROW-NO-PROOF near :11499, :3339-3344) copies DCUR from the cut to its terminal, DCUR shares no push with pd, so NZ-POPPED (near :26286) counts every cell of pd as popped: NZ-ARG marks input facts the call left in place as taken (near :26354-26368, :26278-26283), weakening NONZERO facts, and HOP-EVENT (check-walk.f near :369) can record the catch of a cell below the call's inputs, which T0 compiles as a hop call (src/habu/t0.f near :2606-2660); CALL-PASS's made (near :26189) after WIN-STEP's ROW-CUT-PROOF the same; the throw edge carries a special case for it (XE-XPD/XE-XPOST near :11258-11260, :20247-20249, :26149). Acceptance: the call step keeps its popped count (pd's pushes above cd, from the row meet once dot habu-shorten-the-checker-c1692b76's lane B lands) and NZ-POPPED, HOP-EVENT, CALL-PASS and the throw edge read it, XE-XPOST's ROW-SKIP gone; a test whose NONZERO fact or catch hop was wrong on master; every difference among the 9351 programs listed and shown to be the fix; the Zen load not slower. Depends: habu-shorten-the-checker-c1692b76.
