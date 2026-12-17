---
title: Delete the fork-era REPORT pipe branch
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T16:38:42.870168+01:00"
blocks:
  - habu-run-the-clone-c83b365d
---

Problem: src/lib/os-process/posix.f STARTED still reads REPORT as the error pipe an engine before the CLONE_VFORK spawn handed back (REPORT-CELL, REPORT-READ, REPORTED, ERRNO-BUF and STARTED's pipe arm), and src/habu/spawn-abi.f keeps ERRNO-BYTES for it. This tree's engines leave REPORT at -1, so the branch serves only older engines that load this tree: the seed docs/bootstrap.md 'Recovery' runs tools/seed.f on, and x86-64 hosts until habu-run-the-clone-c83b365d closes. Acceptance: REPORT-CELL, REPORT-READ, REPORTED, ERRNO-BUF and STARTED's pipe arm are gone from posix.f (STARTED becomes nip, as os-process/windows.f's is) and SPAWN-ABI:ERRNO-BYTES is gone; the REPORT cell stays, -1, until the request layout changes in one install with its engine. Depends: habu-run-the-clone-c83b365d, and the seed docs/bootstrap.md names rebuilt from a revision with the CLONE_VFORK spawn. Claim: unassigned.
