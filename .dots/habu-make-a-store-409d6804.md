---
title: Make a store again after a cut making
status: open
priority: 3
issue-type: task
created-at: "2026-12-28T11:29:55.371667+01:00"
---

Problem: a power cut while CREATE-STORE runs (src/lib/db.f) can leave the root file without the pages file or the pages without the root; what is left does not open (E-STORE-FILE) and CREATE-STORE refuses to run over it, so a person has to delete it by hand. No acknowledged data is involved. Shown by src/lib/db-crash-test.f (branch smaller), which counts the state as no store yet. Acceptance: after any cut of a store's making the next CREATE-STORE makes it, or the next open finds it whole; a store that holds a commit is never made over; the test's allowance for that state goes. Depends: none. Claim: unassigned.
