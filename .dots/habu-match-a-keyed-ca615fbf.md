---
title: Match a keyed FILTER constant by its key alone
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:18:26.050986+01:00"
---

Problem: for FILTER(?v = c) over a keyed slot the compiler adds the key match but keeps the term comparison (Zen: t1.vetting = knowledge.sparql_string(...)), so both run per row: Zen's FILTER(?v = "verified") stays at 1.93 s where the pattern form with a key takes 48 ms. The store rule (store.f header) says a keyed slot holds c exactly where its key column is one of c's keys. Acceptance: such a FILTER compiles to the key match alone and runs as the pattern form does, answers unchanged. Depends: zen-key-a-fact-3633e641 (Zen).
