---
title: Find why a store client grows per edit
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.732797+01:00"
closed-at: "2026-12-26T16:12:18.122756+01:00"
---

Problem: Maki's service grows ~18.5 MB resident per 14-level edit (80 MB to 868 MB over 17 edits), in its served session's cache file (CACHE-FILE src/lib/db.f:2961; tim, weltbau /tmp/tim-van/spillgrow-keep/for-jerry.md). Acceptance: the cause found with a reproducer; resident memory per edit bounded by the edit's own pages once fixed. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cachegrow.
