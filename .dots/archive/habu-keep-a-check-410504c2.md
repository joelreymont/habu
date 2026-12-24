---
title: "Keep a check's own ids out of the link's table"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:55:40.569055+01:00"
closed-at: "2026-12-24T07:03:18.086379+01:00"
---

Problem: OWN-IDS! (src/habu/linker.f:3469) places every checked part's own records and extents in PLACES under key -2 with a new serial per part; they stay until the table next grows, so own-key probes lengthen from 0.40 to 2.24 per lookup through a link and 29% of filled slots are dead just before the table doubles (65,536 to 131,072 slots at part 101); OWN-IDS! inserts and rehash are ~4% of L3 refills (measurement /tmp/jerry-bugs/measure-link.md, B2). PLACES-ROOM's comment (:1013) says growing drops a finished check's slots; it drops every key -2 slot. Acceptance: a check's own ids live in a table of their own emptied per part; PLACES holds no key -2 entry; cold and warm images byte-identical; SLOT-OTHER?'s L2/L3 refills and warm-build CPU measured before and after. Depends: none. Claim: unassigned.
