---
title: "Write a union's columns only where read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T23:19:33.212137+01:00"
blocks:
  - habu-nest-an-exists-22c99d09
---

Problem: a union writes every branch's variables, NULL in the others, though nothing outside it reads them: N branches of distinct unread variables write N squared columns (an EXISTS over 254 such branches, a 6.9 KB query, writes 958 KB of SQL and peaks at 983,040 of the 1 MiB arena; 255 is rejected). Acceptance: a union carries only the variables read outside it; that query's SQL grows linearly with N and the largest accepted N rises. Depends: habu-nest-an-exists-22c99d09 (RV2-u-f107-185 flips to a slower plan with this change until its filter-linked parts are nested). Claim: unassigned.
