---
title: Charge a body that moves the input cursor with a read of no count
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T17:51:46.100953+01:00"
---

Problem: the walk cannot see a store to the input cursor, so a body that calls DEBUG:STEP (src/habu/stepper.f STEP, which moves the cursor to the input's end) keeps the count of its other reads: /tmp/jerry-stepfix/step1.f (two reads, then DEBUG:STEP, parses: W 3) is rejected E-PARSES-DECL although it reads the rest of the input. Acceptance: a body that moves the cursor has no one read count; step1.f loads under --load, --check and --verify-only. Depends: the one typed cursor cell. Claim: unassigned.
