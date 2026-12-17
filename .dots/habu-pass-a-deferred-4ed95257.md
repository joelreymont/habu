---
title: "Pass a deferred pair's entry to the words that take it back"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T05:06:32.240453+01:00"
---

Problem: U-MOVE (`1 USP +!`), TERM-UNDER? and MOVE-FITS? (src/core/checker.f) take back the pair-stack entry just above USP and restore its CUR- context, TWINS-MAKE (`1 USP +!`) steps over it to keep it and QUOT-PAIR-AS (base = USP) overwrites it, a dependency no comment or signature states; change tvrunovvznuz's direct cell pair must therefore write an entry it never pushes (`a b PAIR -1 USP +!`), and its first build without that write changed 5 rejections. Acceptance: these words take the pair they defer or inspect explicitly (the pair and its context from their caller), no caller writes an entry it does not push, rejections and the 9351 programs identical, the Zen load's instructions not higher. Depends: tvrunovvznuz landed.
