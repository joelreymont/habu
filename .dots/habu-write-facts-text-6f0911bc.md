---
title: "Write facts text that reads back for s\" and [package]"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:40:29.923624+01:00"
---

Problem: the keyword effects of s", s\" and [package] (checker.f KEYWORD-EFFECTS, PE-STR-OUT, ( -- str )) render facts text that does not read back as the same effect; no build asks for it today (they are not in WL:PRIMITIVES), so CHECK:FACTS-READ-BACK-MISSES excludes them, but a build that did would get a text that misreads them. Acceptance: their facts text reads back as their effect, and the read-back count includes them. Depends: none. Claim: unassigned.
