---
title: Bound a path nest through a NOT EXISTS or a star link
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:05:03.342214+01:00"
---

Problem: once a nest of path EXISTS is answered as one chain from its key (habu-run-a-nest-63b67192), a level stays per outer row, and the levels above it multiply, where its link is a '*' or '?' walk between two variables (a nested EXISTS substitutes a term that answers itself at length zero whether or not it is a graph node; a joined '*' answers only nodes) or a '+' whose end only NOT EXISTS FILTERs test (the chain has no anchor there). Acceptance: such a nest at depth 8 on nest69's data (/home/joel/carl-briefs/zen-load/nest69/) runs in time linear in its depth, answers equal master's where master finishes; no Zen corpus statement worse. Depends: habu-run-a-nest-63b67192.
