---
title: LSP tests end a check without a verdict on cue
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:15:21.698215+01:00"
---

Problem: nine cases in tools/lsp-test-lib.f (incomplete, incomplete-packets and seven -incomplete cases) end the verifier by opening USE-MAX + 1 usings; since 74b27ae7 check.f rejects that (E-USING-OVERFLOW), so the server publishes a rejection, LOGGED waits for 'not checked: exit 89' and suite lsp-boundary hangs. Acceptance: the cases end the server's check at exit 89 through the test's gate, with no input that crashes the checker; lsp-boundary passes. Depends: none. Claim: unassigned.
