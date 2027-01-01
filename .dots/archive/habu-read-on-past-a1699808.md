---
title: "Read on past a rejected definer's name"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:31:48.869388+01:00"
closed-at: "2027-01-01T21:44:16.148537+01:00"
---

Problem: a check ends at the first `variable`, `constant`, `create`, `defer` or `CAST:` whose name is bad or taken, and at any definition into a sealed package, so an editor shows nothing after it; `:` reads on (src/habu/interpreter.f HEAD). Acceptance: each of them with a duplicate name, followed by a word with an unknown token, gives both records and the count 2, and the top-level stack after `constant` is as the load's. Depends: none. Claim: unassigned.
