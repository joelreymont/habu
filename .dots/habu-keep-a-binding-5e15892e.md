---
title: "Keep a binding's skipped bit when it moves"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:30:48.241486+01:00"
---

Problem: src/lib/sparql/emit-table.f MOVE-BINDING says 's takes every field of o' but copies the var, TAKE's fields and always, not the skipped bit (emit-plan.f BINDING-SKIPPED?, 64); emit-binding.f TAKE ('s takes o's sql and what describes it') copies raises but not skipped, which describes the same union column; DROP-MET, KEEP-MET, SCOPE-FIRST and FORGET thus leave the bit with the slot, and emit-table.f:198 reads it (/home/joel/carl-briefs/zen-load/nestdesign-out.md, finding 1). Acceptance: a moved binding keeps every field and a taken one keeps skipped; each statement whose SQL changes is shown to have read a stale bit, with a test that fails before and passes after; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
