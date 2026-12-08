---
title: Free a name rejected in a multi-error load
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:32:06.107863+01:00"
---

Problem: a definition rejected inside CHECK:MULTI-ERR-BEGIN ... CHECK:MULTI-ERR-END is not found afterwards, yet a later load that defines the same name is rejected E-DUPLICATE-DEFINITION: /tmp/jerry-kai/doeshead2/dup.f loads ': BADX ( n -- ) drop drop ;' in two such loads and the second is rejected. Suspected, not shown: CHECKER-CERT-DUP? in CHECK:DEFINITION (src/core/check-hook.f:610) keeps the rejected name. Acceptance: the program's second load reports the same rejection as the first, not E-DUPLICATE-DEFINITION, as a test. Depends: none. Claim: unassigned.
