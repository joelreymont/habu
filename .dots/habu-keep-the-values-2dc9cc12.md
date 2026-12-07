---
title: Keep the values below a failed call
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:06:36.491612+01:00"
---

Problem: after a call that fails to check, the checker's stack (DCUR) becomes the callee's outputs on a fresh row (CHECKER-STEP-UNJ / STEP-CALL, src/core/checker.f), so the values below the callee's inputs are lost and the rejection's inferred line is wrong: `: X ( n SPAN:span<n> -- n ) SPAN:BYTES SPAN:CELL-LEN ;` infers `n span:span<n> -- n` where the stack after the call holds two cells (`-- n n`). Acceptance: after a failed call the stack is the row below the callee's inputs with the callee's declared outputs on top; that example's inferred line ends `-- n n`; a test asserts it beside the existing inferred-line tests. Depends: none. Claim: unassigned.
