---
title: Meet sibling OPTIONALs in linear SQL
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:43:12.086536+01:00"
---

Problem: k OPTIONALs side by side that bind one variable write SQL quadratic in k, since each meeting repeats the COALESCE of every earlier one: 64 of OPTIONAL { ?s <zen:has> ?v } on test/sparql/wide-store.json (1,890 characters) write 1,232,411 bytes of SQL. Acceptance: SQL linear in k for that shape, guarded and unguarded object columns, within HEAVY-MAP by a heavy family; answers unchanged; no corpus statement slower. Depends: none.
