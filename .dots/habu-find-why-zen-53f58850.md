---
title: "Find why Zen's instruction count moves with engine layout"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T17:05:14.322878+01:00"
---

Problem: two engines whose only difference is a word nothing calls count different instructions on the Zen load (199K of 12.03G, found by the float-argument lane: an engine with HEAD-CROSS added but never called counted 199K above its parent, more than a later engine that runs HEAD-CROSS); a deterministic count that moves with code layout and not with work blurs every small comparison. Hypothesis to test first: code that builds an absolute address (movz/movk) takes as many instructions as the address's nonzero 16-bit halves, so moving data or code changes compiled code; other candidates are address-keyed hashing and alignment-dependent copies. Acceptance: the cause named with evidence (the words whose counts differ between two such engines, and why), then fixed at its cause or shown inherent with the reason in the code's comment. Depends: none.
