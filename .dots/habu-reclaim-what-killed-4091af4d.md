---
title: Reclaim what killed builds leave in an out root
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:23:46.508945+01:00"
---

Problem: a build killed by SIGKILL or a power cut leaves the .tmp- siblings of the objects it was writing beside their targets (src/lib/fs-mutate.f STAGED-REPLACE; the exit registry removes them only on an orderly exit), and every hb whose stamp differs leaves a whole obj/<stamp> tree; nothing removes either (src/lib/build-out.f), so an out root grows with every killed build and every hb version. Acceptance: a later build removes a killed build's siblings and never a running build's, and an out root does not grow without bound across hb versions. Depends: none. Claim: unassigned.
