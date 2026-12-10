---
title: Check a file that sets its own source root
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:57:56.256687+01:00"
---

Problem: tools/check.f stops at a SOURCE-ROOT:ROOT! (src/core/include.f:999) and verifies nothing after it in the file or any file that loads it (W-CHECK-STOPPED), so a file whose root is computed from its own path, as Zen's src/jobs/worker.f:4-5 (SOURCE-ROOT:ACTIVE-SOURCE, DIRNAME twice, ROOT!), is checked only at run time; reproducer /tmp/carl-ckroot/a/b/r.f (an E-MISMATCH definition after the ROOT! line passes the check with rc 1, the same definition alone is rejected rc 70). Acceptance: check.f --verify-only on Zen's src/jobs/worker.f checks every definition after its root is set (a mismatch after line 5 is rejected); no runtime check added; statements and builds identical. Depends: none. Claim: unassigned.
