---
title: "Find why the check stops at diag-position-test's MAIN"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:13:50.999669+01:00"
---

Problem: on master b3931e01, `bin/hb --load tools/check.f -- --verify-only test/diag-position-test.f` exits 1 with W-CHECK-STOPPED at MAIN (:5607): the check takes MAIN to parse with no `parses:` declaration, yet no word in the file calls parse-name or evaluate outside string fixtures, and the suite runs MAIN as a plain call. Acceptance: the word MAIN reaches that the check takes to parse is named with its cause; if the cause lies in src/habu/verify-source.f it becomes an acceptance case of habu-check-src-through-1198f4ed, else it is fixed where it lies and the file checks rc 0. Depends: none. Claim: unassigned.
