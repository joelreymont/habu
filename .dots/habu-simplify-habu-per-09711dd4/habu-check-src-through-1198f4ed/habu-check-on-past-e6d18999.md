---
title: "Check on past a rejected word's undefine"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:25.610051+01:00"
closed-at: "2027-01-02T12:29:58.877416+01:00"
---

Problem: in hb --check, 'generates: Z' and 'undefine Z' of a rejected Z, and 'defer D ( nosuch -- )' or 'TYPED-VARIABLE V nosuch', end the file or add a second rejection, where parses: and names: of a rejected word mark nothing (src/core/check-walk.f REJECTED-AHEAD?). Acceptance: each is one rejection at most and the check reads on. Depends: none. Claim: unassigned.
