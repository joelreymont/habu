---
title: Check a die inside a loop without an open control structure
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:56:16.137790+01:00"
---

Problem: ': T ( -- ) begin s" x" 1 die true until ;' is rejected E-CONTROL-OPEN although the source closes the loop, and that rejection replaces an earlier E-MISMATCH in the same definition. Acceptance: such a definition loads, or is rejected only for what is wrong in it; a test holds it. Depends: none. Claim: unassigned.
