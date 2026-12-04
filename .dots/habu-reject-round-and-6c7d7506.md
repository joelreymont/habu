---
title: Reject ROUND and CEIL growth past MOST-WHOLE
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T16:37:05.635030+02:00"
---

Problem: src/lib/decimal.f ROUND and CEIL round up through CUT-TO, which never checks MOST-WHOLE, so 131072 nines and .5 rounded or ceiled to 0 places keeps 131073 whole digits, though their comments say a rejected growth leaves the number as it was. Acceptance: both throw E-OVERFLOW with WHOLE's reason and leave the number as it was; decimal-test covers it. Depends: none. Claim: agent=otto-decimal-growth workspace=.jj-ws.noindex/habu-reject-round-and-6c7d7506.
