---
title: Grow arena chunks from 16 to 64 KiB and map a large block alone
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T21:24:10.958357+01:00"
closed-at: "2026-11-30T21:48:58.135272+01:00"
---

Problem: src/lib/arena.f maps every chunk as whole 64 KiB pages and abandons a chunk's tail when a block does not fit, and a child takes 4 KiB of its parent then maps whole pages: a SPARQL compile loses up to 241,768 B in tails (/tmp/carl-f1/repro.f in 0) and a child arena costs its parent a page (/tmp/carl-tw outputs). Acceptance: an arena's chunks run 16, 32, 64 KiB; a request of 16 KiB or more that does not fit is mapped alone in 16 KiB granules while the newest chunk goes on filling; a child is its own chain taking no bytes of its parent; CUT leaves children, RESET and RELEASE end them; arena-test's model checks each; no tw-probe family abandons a tail of 16 KiB or more; Habu builds cold and warm equal. Depends: none.
