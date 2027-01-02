---
title: Report a rejected does> definer once
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:31:48.878923+01:00"
closed-at: "2027-01-01T22:04:20.794449+01:00"
---

Problem: in a check, a `does>` definer the checker rejects gives follow-on records: a word that calls it gets E-DOES-UNCREATED and the names it would make are E-UNDEFINED (src/compiler/native/does-frame.f, src/core/check-walk.f MULTI-REJECTED). Acceptance: one rejected definer, two words made with it and a word using them give the definer's record alone. Depends: none. Claim: unassigned.
