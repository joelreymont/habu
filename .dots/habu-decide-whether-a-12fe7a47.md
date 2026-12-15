---
title: "Decide whether a chain compression can seal a quotation's tail"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T00:08:35.413192+01:00"
---

Problem: QUOT-TAIL-HELD? (src/core/checker.f near :12011) treats trail tags 12 and 13 like binds (tag 0, 1) of an older variable, and its answer decides `sealed` (near :31235); T-COMPRESS (near :3109) writes tag-12 entries when it shortens a chain to the same end, which binds nothing, and TRAIL-CHANGES-OLD? (near :12002) reads 12-14 as unlinks that move no type. So whether a walk happened to compress a chain (which caches such as NEWEST decide) may change a verdict. Acceptance: either a program whose verdict or message differs with and without a compression before the check, and the fix that makes QUOT-TAIL-HELD? count only what binds, with that program as a test; or the reason from the code that every tag-12 or 13 entry QUOT-TAIL-HELD? can see is a real rebind, written as its comment. Depends: none.
