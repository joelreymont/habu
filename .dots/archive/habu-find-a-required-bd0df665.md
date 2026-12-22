---
title: Find a required file without scanning every entry
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:01:18.212012+01:00"
closed-at: "2026-12-22T18:15:02.425880+01:00"
---

Problem: src/core/include.f ENTRY-OF (~1487) and BOOT-ENTRY-OF (~1622) compare the path with every require entry, so a load costs the square of its requires: about 0.65% of loading Zen's server on master (perf record by word, neubau, 2026-12-22). Acceptance: a lookup visits only entries whose path could match; the same entries found; fewer instructions loading Zen's server; warm and cold builds unchanged. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-entryidx.
