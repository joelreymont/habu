---
title: "Say why a TRUSTED: body cannot call evaluate"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:31:48.889635+01:00"
closed-at: "2027-01-01T21:39:35.813261+01:00"
---

Problem: `TRUSTED: E ( str -- ) evaluate ;` is E-NELAB-BUNDLE, 'loses the width of a multi-cell value', with the help to take the value apart with MATCH; the cause is that evaluate's effect is not known, and no MATCH cures it. Acceptance: the record names evaluate's unknown effect and its help names evaluate-closed, as a `:` body's E-UNSAFE does. Depends: none. Claim: unassigned.
