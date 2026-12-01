---
title: Properties for tier 0 operators, loops and literals
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.433818+01:00"
---

Problem: test/prim-parity.f passes operands through locals (:153-170), so tier 0's folded and literal forms (src/habu/t0.f:519-585) are never compared with PRIM-REF; loop tests (native-plusloop.f, catch-frame.f) go two levels deep, with no generated nests of j, leave, unloop and throw; formatted floats and integers are not read back as literals. Acceptance: each binary op in its four spellings matches PRIM-REF natively and in Wasm; trip counts match the loop rule (docs/forth.md:1911-1920); generated nests 1-4 deep run as a model says; literals read back to the same bits. Depends: none.
