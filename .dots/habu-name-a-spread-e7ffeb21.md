---
title: "Name a spread's parts once per variable"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:13:50.731650+01:00"
---

Problem: PART-NAME$ (src/lib/sparql/emit-binding.f, beside COLUMN-SPREAD) allocates a new vK_i string for every part on every re-spread, in place or fresh, though the name depends only on the variable and the part's index; a compile that re-spreads a binding many times keeps every copy until its allocator ends. Acceptance: a re-spread allocates no part name already made for that variable and index; every corpus statement byte-identical; no peak rises. Depends: habu-give-back-a-afd0eedc.
