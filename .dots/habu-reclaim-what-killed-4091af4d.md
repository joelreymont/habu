---
title: Reclaim what killed builds leave in an out root
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:23:46.508945+01:00"
---

Problem: under an out root, the kernel object and its inputs file (tools/hb-build-core.f KERNEL-WRITE :554, :568), the file at tools/hb-build-core.f:139 and the link's outputs (src/habu/link-map.f:352, src/habu/link-data.f:750, when their path is under the out root) are written through .tmp- siblings beside their targets, which a killed build leaves for good; KERNEL-WRITE also keeps every kernel object an inputs file ever named. Acceptance: every sibling under an out root is written in the process's stage directory (BUILD-OUT:STAGE$), so the next entering reclaims a killed build's; a live tree keeps one kernel object per kernel directory. Depends: none. Claim: unassigned.
