---
title: "Keep a stated failure's text past an evaluate or include boundary"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T12:26:14.439371+01:00"
---

Problem: a stated failure (a fault's text, or any stated code 1-255) inside evaluated or included text, caught outside it, answers no text: interpreter.f LEFT (~3740-3745) rethrows 1-255 as a new plain throw (inferred by the fault-text design, not run). Acceptance: reproduce; the text reaches a catch outside the boundary, as habu-throw-a-caught-06785510 did for catches in one unit; a test. Depends: none. Claim: unassigned.
