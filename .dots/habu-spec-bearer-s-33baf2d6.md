---
title: "Spec bearer's key-set round"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T16:16:14.891398+01:00"
---

Problem: src/lib/net/bearer.f's key-set fetch round coordinates tasks (one task fetches, others park in AWAIT until RETURNED wakes them), but spec/BearerEntries.tla leaves out the key set's fetch, so no TLA+ spec covers it (AGENTS.md: a machine that coordinates tasks has a spec TLC checks). Acceptance: a spec of the round (fetch, park, halt, wake, a failed fetch) whose step-to-code map cites bearer.f, checked by TLC through norbert. Depends: the halt-aware wait change (jb-haltwait) landing. Claim: unassigned.
