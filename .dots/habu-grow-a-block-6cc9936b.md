---
title: Grow a block alone without holding both copies
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:46:30.111766+01:00"
---

Problem: src/lib/arena.f REGROW-LONE maps the new size, copies the block and only then unmaps the old one, so a growing block alone holds both mappings at once: rec7's one-pass READ-CONSTANTS (store.f, change kvlrulut in carl-rec7) raises the short-keys k=4101 peaks by 112 KiB each, past the one-chunk rule, and every large growing vector pays the copy. A remap must keep the block at a multiple of LARGEST (ALONE?). Acceptance: a block alone grows without both mappings counted at once and without a byte copy where the system can move pages; rec7's change then lands with no peak up; no corpus compile costs more. Depends: none.
