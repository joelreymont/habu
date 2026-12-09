---
title: "Free a union's branch copies after its fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T14:23:45.890638+01:00"
---

Problem: at emit-test's "empty branches" k=1568 peak (+PROJECTED, emit.f ~250) about 515 KB of 999,424 mapped is dead: the branch copies UNION-ITEM/+CHAIN/COPY-PARTS make in plan AL (src/lib/sparql/emit-item.f ~368, ~2204, ~2235; COPY-CLAUSE emit-plan.f ~1258; COPY-BINDINGS emit-item.f ~225), last read by the union's fold, last the compile; +CHAIN's SPINE (~2208) is allocated in the work arena without a mark; +CELL-BINDINGS (~1639) grows the BIND vector by doubling, leaving 46,592 B of old buffers. Acceptance: no byte of these lasts to the peak once nothing reads it; statements identical; no peak up; no accepted limit down. Depends: none. Claim: unassigned.
