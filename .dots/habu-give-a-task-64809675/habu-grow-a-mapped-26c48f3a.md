---
title: Grow a mapped block-heap block with mremap on Linux
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:23.577852+01:00"
closed-at: "2027-01-01T07:16:38.161393+01:00"
---

Problem: BLOCK-HEAP grows a mapped block by copying into a fresh mapping, 12 times glibc's instructions and 63 times its page faults on the hunt's 8 MiB growth probe; glibc's realloc and DYNAMIC-STORAGE move such a block with mremap. Acceptance: on Linux a mapped block grows by mremap; the 8 MiB probe within glibc's cost. Depends: none. Claim: unassigned.
