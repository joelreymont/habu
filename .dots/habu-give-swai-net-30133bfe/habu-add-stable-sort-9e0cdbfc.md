---
title: Add STABLE-SORT!
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:40.109645+01:00"
closed-at: "2026-12-03T13:54:13.649307+01:00"
---

Problem: SORT! is heapsort and reorders equal items; swai's findings order needs a stable sort (Engine.fs:210). Acceptance: STABLE-SORT! beside SORT! in src/lib/sort.f, same arguments ( ^a n [ a a -- bool ] -- ); a test shows ties keep their order. Depends: none. Claim: unassigned.
