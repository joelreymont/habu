---
title: Mark a top-level run through execute
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:04:29.732976+01:00"
---

Problem: ' W execute at top level runs W, but TOP-OPERAND (src/habu/verify-source.f) resolves the tick with runs false and places no mark, and execute has no facts, so a W that evaluates a type declaration (REG: s" NEWTYPE p11-t" evaluate-closed) leaves a later : X ( p11-t -- ) rejected E-UNKNOWN-SIGNATURE-TYPE by check.f while the run accepts it; on master too (round-3 review of change zxrlxsky, 2026-12-21). Acceptance: a top-level execute of a ticked word places the marks that word's run would (the one judgment, RUN-MARKS), so check.f defers as the run allows; a test failing before. Depends: change zxrlxsky landed. Claim: unassigned.
