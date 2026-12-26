---
title: "Map a served cache's pages once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-26T16:12:36.947678+01:00"
---

Problem: a handle's pages map grows by a new extent of twice the pages mapped from byte 0 (GROW src/lib/db.f:353, NEW-EXTENT :329-336), and older extents stay mapped until the whole map is freed (FREE-MAP :356) because KIND-AT reads their kind marks and MAPPED lends pointers into a handle's own extent; so address space reaches up to ~4x the file and Rss counts a page once per extent it was read through (served-cache hunt 2026-12-24: 99 MB of mappings for a 55 MB file, Rss 77 MB vs Pss 50 MB; tim's 147 vs 74 MB). Acceptance: each page of a pages file is mapped once at a time; Rss equals Pss for a sole reader; no lent pointer outlives its mapping. Depends: none. Claim: unassigned.
