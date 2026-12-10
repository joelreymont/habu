---
title: Find what writes nine type-variable planes whole
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:22.904108+01:00"
---

Problem: after the Zen load the TV planes 0, 1, 10, 11, 15, 16, 18, 20 and 23 (TVT, RVT, TVK, NSCOPE, TVP, NLINEAR, TVO, TVS, TVT-AT) are fully resident at 80 KB each, so something writes across their whole length. Acceptance: each plane is resident only where a type variable was made, or the reason it must be whole is stated beside it. Depends: none. Claim: unassigned.
