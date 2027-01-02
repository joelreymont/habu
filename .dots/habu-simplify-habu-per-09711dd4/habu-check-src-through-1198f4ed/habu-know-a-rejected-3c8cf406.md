---
title: "Know a rejected type's words in a check"
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:25.623057+01:00"
---

Problem: a rejected STRUCTURE, NEWTYPE, DEFTYPE or ENUM leaves no record of its names, so hb --check reports each later use of its type or its generated words again. Acceptance: one rejected declaration is one rejection, however often its names are used after. Depends: none. Claim: unassigned.
