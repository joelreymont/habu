---
title: "Cut the compile's repeated lookups"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:07:24.757070+01:00"
---

Problem: FIND-VAR, PART@, origin text compares, +TERM-FLAGS's member searches and per-append statement overhead answer the same questions many times per compile (compile-hunt-table.txt). Acceptance: each kept item's lane lands with statements byte-identical and the profile's counts for it near the distinct questions; items dropped say why. Depends: none.
