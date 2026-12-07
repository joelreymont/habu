---
title: Correct what the help says recurse calls
status: open
priority: 3
issue-type: task
created-at: "2026-12-07T23:43:33.174724+01:00"
---

Problem: src/core/render.f withholds `recurse` from a help line inside a quotation because, its comment says, `recurse` there calls the quotation; a run shows it calls the definition. Acceptance: the comment is true and the help offers `recurse` in a quotation wherever it offers it in the body, with a test of the help line. Depends: none. Claim: unassigned.
