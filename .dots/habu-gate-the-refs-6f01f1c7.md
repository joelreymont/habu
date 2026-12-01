---
title: "Gate the refs-halt cases on the request's checks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T12:37:39.910547+01:00"
---

Problem: the lsp-boundary refs-halt cases (references-eof, -fault, -cancel, -modified, -unrelated, -growth, rename-modified; tools/lsp-test-lib.f:6692-6800) write their next turn once d.f's list is heard and assume the server reads it before the request's first check ends (:694-702); a starved test lets the request finish and e.f's list come first, so the cases fail under load (phil's reproducer /tmp/phil-habu-lsp-race.md). Acceptance: each case's next turn is in the server's input before the request's first gathered check can end, whatever the test's delay; the cases pass with a 2000 ms delay before the next turn. Depends: none. Claim: unassigned.
