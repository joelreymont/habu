---
title: Stop charging a run of an input a callee hands back
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:57:49.421956+01:00"
---

Problem: a definition that runs its own declared quotation input after passing it through a callee's output (`defer D0 ( -- )  : ID ( a -- a ) ;  : CB ( [ -- renders ] -- ) ID execute ;  : U ( -- ) [: ;] CB ;  : SET ( -- ) ['] U is D0 ;` is rejected at U) is charged the input's stated facts, so a caller handing a quotation with no facts is rejected; installed rejects it too. The card says a parameter the callee only runs charges the caller with its facts. Cause: an own input term's stated facts count as facts that reached it and travel forward through the callee's output, so the run of that output charges the definition while callers are also charged along their flows (ruling 30a of the flows design covers direct runs only). Acceptance: v3 loads; a run of a fetched or literal value still charges its facts; a declared input stored where its stated facts do not fit is still rejected at the definition. Depends: the flows feature ("Judge quotation facts along flows") on master. Claim: unassigned.
