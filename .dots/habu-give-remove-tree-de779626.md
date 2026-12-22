---
title: "Give REMOVE-TREE's walk one path buffer"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.711068+01:00"
---

Problem: REMOVE-TREE's walk frames each carry a PATH-CAP slot, unused at all but the top level (src/lib/fs-mutate.f, after 5444113f), so a deep tree takes PATH-CAP per level; WALK-FILES-IF could use one path buffer per walk. Acceptance: one path buffer per walk, the deep-tree tests in fs-mutate still pass. Depends: none. Claim: unassigned.
