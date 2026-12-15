---
title: "Keep RV2-u-f105-207's time in step with its base"
status: open
priority: 2
issue-type: task
blocks:
  - habu-write-a-union-fc3ff234
  - habu-compile-a-union-e5203c3d
created-at: "2026-12-15T21:19:32.859818+01:00"
---

Problem: corpus statement RV2-u-f105-207 passes the 20 s statement_timeout on zen-test's carl_wsjj_grown on master, where it answers in 576 ms on carl_wsjj_plain. With an EXISTS's unconnected parts tested apart (habu-test-an-exists-8e602354) it also passes 20 s on plain: the EXISTS over the group body that joins a∪q with the union { ?v14 <urn:e> <urn:n:21> } UNION { ?v16 <urn:a> ?v14 FILTER(!EXISTS { … GROUP BY … HAVING … }) } is planned, for the first row an EXISTS needs, as a nested loop over a Materialize of that union, which builds the whole union, its NOT EXISTS per row included, for each of 17,997 outer rows that match none (103 ms with enable_nestloop off; plans /tmp/carl-tx2/tx5). Acceptance: on carl_wsjj_grown it answers master's answer within ten times its plain time, and on plain in no more than master's; no corpus statement reads more rows or runs slower. Depends: none. Claim: unassigned.
