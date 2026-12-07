---
title: Reset every name table at each render entry
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:29:37.663527+01:00"
---

Problem: the renderer's entries reset different subsets of its name tables: src/core/check-walk.f:1165, :3584, :3648 and src/core/render.f:773, :786 skip RROW-N; render.f:1186, :3113 and check-walk.f:3800 skip RATOM-N. A diagnostic after a render that named 26 or more rows names its rows from where that render stopped (`$28`), and fresh atoms likewise. Acceptance: one word resets SEEN, RATOM-N, NLET and RROW-N and every entry calls it; a diagnostic after a 28-row facts render names its rows from A. Depends: none. Claim: unassigned.
