---
title: "Publish the checker's reserved field names"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:30:20.250908+01:00"
---

Problem: tools/com-bind-lib.f:1549-1556 RESERVED-FIELD? copies the field names STRUCTURE rejects (E-PF-NAME), because the checker keeps PF-RESERVED? (src/core/type-family.f:2433-2442) private; the copy already lacks encode and decode and drifts with every change (stuart). Acceptance: a public CHECK:FIELD-NAME-BAD? ( str -- bool ) is the checker's own test, as CHECK:DEF-NAME-BAD? is (src/core/sumtype.f:18), with a test; com-bind then calls it (stuart's lane). Depends: none. Claim: jerry, lane jb-fieldname.
