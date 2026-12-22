---
title: Share one halt-aware wait list
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T16:27:20.053212+01:00"
---

Problem: the waiter record and PARK, UNPARK, WOKEN are copied word for word in src/lib/net/bearer.f and src/lib/net/web-session.f (halt-aware wait change, review 2026-12-22), and src/lib/db.f's AWAIT/WITH-TURN has its own variant of the same park, serve-a-halt, wake pattern. Acceptance: one library holds the parked-waiter list (link before the check, serve a halt before every wait, wake every parked task, unlink in a finally) and all three use it; its public names approved by the user; each spec that models a user still maps to code. Depends: the halt-aware wait change (jb-haltwait) landing. Claim: unassigned.
