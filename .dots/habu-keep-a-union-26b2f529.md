---
title: Keep a union column typed whatever its order
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:21:29.894099+01:00"
blocks:
  - habu-meet-a-native-3d336ace
---

Problem: src/lib/sparql/emit-table.f's fold of a union column's forms still makes a jsonb term of two meetings: a native of one root with a native of another, whose result depends on the branches' order, and a spread with a constant. Each row of both is built and read back as JSON. Acceptance: either is a spread of both branches' parts whatever the order, answers unchanged, compile memory within 1 MiB and no Zen corpus query slower. Depends: 3d336ace.
