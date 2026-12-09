---
title: "Free a union's branch copies after its fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T14:23:45.890638+01:00"
---

Problem: the branch copies UNION-ITEM, +CHAIN and COPY-PARTS make in plan AL (src/lib/sparql/emit-item.f ~2253, ~2220, ~368; COPY-CLAUSE emit-plan.f ~1258; COPY-BINDINGS emit-item.f ~225), last read by the union's fold, last the compile, stand at emit-test's "empty branches" peak (+PROJECTED, emit.f ~250). Acceptance: no byte of these lasts to the peak once nothing reads it; statements identical; a whole-call peak rises by at most one 64 KiB chunk; no accepted limit down. Depends: none. Claim: unassigned.
