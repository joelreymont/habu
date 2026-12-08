---
title: "Find own-optionals' planning past its level count"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.535481+01:00"
---

Problem: own-optionals at k=113 (the planner stack's largest accepted; master accepts 126, m.peaks base41 line 189) plans in 80,904 KB where the level sums count at most 65,536. Acceptance: the cause found (what the 15 MB past the level count is) and fixed in the statement written or the level count, so the largest accepted size plans within 64 MB, measured with KB-ON. Depends: habu-keep-a-store-917cd7ef.
