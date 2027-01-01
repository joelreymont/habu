---
title: "Reject an enum variant as a buffer's byte count"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.882675+01:00"
closed-at: "2027-01-01T21:16:47.294322+01:00"
---

Problem: ENUM c red blue ;ENUM then STRUCTURE s BUFFER id C:BLUE ;STRUCTURE loads, taking the variant's tag 1 as the count; C:RED, tag 0, is E-BAD-DECLARATION. The card says the count is a number literal or a constant's name. Acceptance: both variants are rejected alike, on the load and the check, with a case in test/structure-decl-suite.f. Depends: none. Claim: unassigned.
