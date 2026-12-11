---
title: "Size a fence's bindings once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:07:05.523204+01:00"
---

Problem: OPEN-FENCE (src/lib/sparql/emit-fold.f) starts each fence's bindings with al 0 BINDINGS-IN, so the vector doubles; at 15,360 bytes it cannot grow in place (region.f: a record of CHUNK-BYTES or more never does) and maps a new 15,384-byte block, whose leftover is carved into CLAUSE-COL vectors that last the whole level: 76,920 bytes at 120 sibling OPTIONALs on wide-store (lane pfmem's trace). Acceptance: each fence's bindings vector is made once at r's binding count; the compile peak of 120 sibling OPTIONALs drops; no peak rises; statements identical. Depends: none.
