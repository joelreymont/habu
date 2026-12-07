---
title: Meet a native and a spread branch in a spread
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:53:45.507294+01:00"
blocks:
  - habu-write-an-unbound-e9c8da2b
---

Problem: a union column one branch binds native and another as a spread turns into a jsonb term (src/lib/sparql/emit-table.f's fold table), so each row of both is built and read back as JSON: 200 ms against 85 for the facts of Tender's whole-project query (Zen corpus tender-now.jsonl line 2). Acceptance: such a column is a spread of both branches' parts; compile memory within 1 MiB and planning no slower; answers unchanged and no Zen corpus query slower. Depends: e9c8da2b.
