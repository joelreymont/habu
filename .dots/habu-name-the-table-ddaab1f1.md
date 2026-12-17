---
title: Name the table a failed arena map was for
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T02:55:16.715271+01:00"
---

Problem: ARENA-ALLOC-BYTES and ARENA-BYTES-GROW (src/core/arena-alloc.f) reject a failed map as "a checker arena" whatever the store, so the loader's entry table (ENTRY-GROW, since change kqrrwrssuuqk) and its slots (src/core/include.f near :938-943) report as a checker arena where the entry table's own message named it. Acceptance: a failed map names the store it was for (the caller passes its name), each caller's message as accurate as before arena growth was shared; a test or probe shows the entry table's name. Depends: none.
