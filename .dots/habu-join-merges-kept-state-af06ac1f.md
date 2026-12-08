---
title: "Keep a join from marking its other arm kept"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T10:30:00+01:00"
---

Problem: `TYPED-VARIABLE KV [ -- ]`, `TYPED-VARIABLE FL bool`, `: R2 ( [ -- ] [ -- ] -- ) {: q k :} FL @ if k else q then execute k KV ! ;`, `: T ( -- ) [: parse-name drop ;] [: ;] R2 ;` is rejected E-MISMATCH ("this quotation does more than the type that keeps it states") though only k is stored and q is only run; without the join (`q execute k execute k KV !`) it loads. Cause: the join at `then` pairs the arms' block variables (BLOCK-PAIR, src/core/checker.f), so k's kept scope state (NS-KEPT from `KV !`) becomes q's: kept-ness flows from a joined value to each arm, never between arms. The recursive form (`a 0 > if k else q then execute k KV ! a 0 > if a 1- [: parse-name drop ;] k RECURSE then`) is rejected the same way. Acceptance: both programs load; a store of the joined value itself (`FL @ if k else q then KV !`) still marks both arms kept, so T is then rejected. Depends: none. Claim: unassigned.
