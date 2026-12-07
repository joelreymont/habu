---
title: Let the effect writer hold every value
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:21:48.713793+01:00"
---

Problem: src/core/render.f:329 RBUF holds EFFECT-DEPTH-MAX values, but a nested quotation's row pushes above every row that holds it, while the checker's TERM-DEPTH (src/core/checker.f:3503) counts only the values above a quotation. A word holding 1100 values beside a quotation that drops 1100 passes the checker, then RBUF+ (render.f:339) runs out: without a declared effect the word is left unrecorded with a wrong reason; with one, loading dies rc 89 'the facts text written for `w` cannot say its effect'. Acceptance: RBUF grows as it fills; both forms record and their callers check; UNSAID-DEPTH, RLOST and CUT-MARK go. Depends: none. Claim: unassigned.
