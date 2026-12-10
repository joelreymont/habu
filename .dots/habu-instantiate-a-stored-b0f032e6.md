---
title: Instantiate a stored quotation once per part
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:35:23.786411+01:00"
---

Problem: a call of a word whose recorded effect reuses one quotation term at every level costs per path: after `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : Z [: ;] W W W W W W W W W W W W W W ;`, `: Y ( -- ) Z drop ;` builds 2^15-1 quotation terms, since E-INST-FROM's quotation arm (src/core/checker.f) builds a term for each path through a stored node, and RENEW* then copies each, looking up every copy with COPY-OF's scan. Sharing the built term among paths, as the param arm does, would give places that need their own terms one term between them. Acceptance: Y's check time grows linearly with the count of W; every answer unchanged. Depends: habu-stop-charging-a-8ba749a8. Claim: unassigned.
