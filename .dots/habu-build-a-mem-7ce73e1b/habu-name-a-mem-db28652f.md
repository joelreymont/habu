---
title: Name a memory row by the first caller where its bytes split
status: closed
priority: 2
issue-type: task
created-at: "2026-12-11T01:52:02.600728+01:00"
closed-at: "2026-12-11T08:27:53.580390+01:00"
---

Problem: the memory report's callers are immediate, and on the Zen load the first and second callers are generic growers (ARENA-BYTES-GROW 22.5 MB, ARENA-ALLOC, ALLOC:RESIZE, then TYPE-DECL:REG-GROW1, TFAM:GROW); the word that answers (CHECK:USIGS-GROW) is five levels up. The file holds whole chains. Acceptance: tools/memory-report.f's caller line for an allocating word passes over every frame whose bytes divide among callers and names the first frame above that does not divide them (the word that owns all of them), at any depth; on the Zen load the checker stores' rows name their own grow words. Depends: none. Claim: unassigned.
