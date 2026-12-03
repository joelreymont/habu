---
title: "Check the JSON writer's spans and state statically"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T20:18:29.568078+01:00"
---

Problem: src/lib/json/write.f JW-SPAN (:112), JW-ALIAS (:120), UTF8:VALID? in JW-QUOTED and the E-JSON-WRITE-STATE tests (JW-OUT, JW-TOKEN's quoting arm) check at run time what the checker could prove: a str's span is readable, a source does not overlap the output, text is UTF-8, the writer is open and in a state that takes the call. Acceptance: a design that proves each statically or names the one it cannot, and its lanes. Depends: none. Claim: unassigned.
