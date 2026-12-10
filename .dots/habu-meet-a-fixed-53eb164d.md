---
title: Meet a fixed constant inside a union fence
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T07:33:05.180104+01:00"
---

Problem: a constant whose variable a native column took over before the union folds (a second union on the same variable, or a triple between), or whose item folds after the union, still meets a fenced union outside its fence, so the arms scan whole (cbdesign-out.md section 8 (c), /home/joel/carl-briefs/zen-load). Acceptance: such a constant is written inside the fence from the group's fixes as a move, never a copy; the arms show an Index Cond on it; answers equal. Depends: the constant-meet lane (cb1) and the FILTER-move lane landed. Claim: unassigned.
