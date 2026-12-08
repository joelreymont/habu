---
title: Read a key set Zen sends in name order
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.833909+01:00"
---

Problem: READ-MEMBERS (src/lib/sparql/store.f) counts each key set in a second scan (COUNT-MEMBERS :893, 12.9 us of q953's 495 us compile) and sorts it (ORDER-OF :632, KEEP-SORTED :654, 17.5 us), because the keys text Zen sends (Zen src/sparql.f:408-411) gives neither order nor count; reading a set without its count grows a vector to twice the members' bytes (+112 KiB at 4,101 members). Acceptance: Zen sends each set's members in the order READ-MEMBERS keeps, with their count, its reader landed first; Habu reads each set in one scan into an exactly sized vector, sorts nothing and rejects a set out of order. Depends: none.
