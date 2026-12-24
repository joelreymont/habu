---
title: Report the fault a property case met
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:40:40.089912+01:00"
closed-at: "2026-12-24T06:49:05.399356+01:00"
---

Problem: when a file write fails inside a case (a full disk), src/lib/property.f retries the case on the broken transaction and reports DB:E-STATE in place of the write's own error (carl /tmp/carl-jerry-1224.md item 4; reproducer: Zen's test/search-index.f under ulimit -f with a size the store passes, case 26, seed 150965775). Acceptance: the runner reports the first fault a case met, with its reason; a test that injects a write failure into a case. Depends: none. Claim: unassigned.
