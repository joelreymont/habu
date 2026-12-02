---
title: "Store a ran word's reach once per build"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.430105+01:00"
---

Problem: linker.f:1436 RAN-FILES+ and :1357 SEE write WORDS and EXTENTS rows per reached record per part: Maki's objects are 115 MB for a 14.5 MB program (WORDS 40 MB, EXTENTS 29 MB; 1.25M rows, 32k distinct); WORDS-CK/EXTENTS-CK/HEADER-CK are 42% of a warm Maki build. Acceptance: a part records the words it ran and each ran word's reach is stored once; object bytes and warm Maki time measured before/after; warm==cold. Depends: none. Claim: unassigned.
