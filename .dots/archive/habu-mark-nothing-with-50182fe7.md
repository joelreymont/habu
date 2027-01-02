---
title: "Mark nothing with parses: after a dropped name"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:48:15.426807+01:00"
closed-at: "2027-01-02T06:50:29.950516+01:00"
---

Problem: in hb --check, `parses: A 1` after a rejected definition of A adds E-PARSES-DECL and ends the file, a false record of the kind `immediate` and `keep-call` no longer give (src/habu/interpreter.f DROPPED?). Acceptance: it marks nothing and the check reads on; a parses: naming no word at all is still rejected. Depends: none. Claim: unassigned.
