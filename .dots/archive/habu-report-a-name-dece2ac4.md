---
title: Report a name rejected at its head once
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:48:15.436684+01:00"
closed-at: "2027-01-02T06:50:29.781576+01:00"
---

Problem: in hb --check, `CAST: X ( n -- nosuch )` or `: X ( -- nosuch ) ... ;` is reported, and each later definition that mentions X adds an E-UNDEFINED of its own, though docs/architecture.md says a definition whose first defect is a mention of a rejected word is counted without being reported. X's name was dropped before CHECK:REJECTED-DECLARED could note it. Acceptance: such a mention adds no record and its definition is counted as rejected. Depends: none. Claim: unassigned.
