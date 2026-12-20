---
title: "State the reason of every bare throw in package FS's other files"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T14:22:54.206790+01:00"
---

Problem (fs.f review, 2026-12-20): after fs.f's bare throws state their reason, package FS's other files still throw bare with FS:ERRNO 0 and no text: fs-anchored.f:82, 103, 107, 119, 233, 424, 427 (and :152, :157 throw E-FS-STAT without CAUSE-CLEAR, leaving a stale errno); fs-identity.f:40; fs-mutate.f:94-105, 369, 424, 531-540, 585-586, 644-645, 664, 684, 935, 962, 974, 1090-1092, 1174, 1211, 1468-1480, 1524, 1668, 1711; fs-list.f:75, 80, 83, 125, 127, 237. Acceptance: each states what happened through fs.f's private helpers (or FS:ERRNO-STOP after a failed call), no errno cited that its call did not set, codes unchanged; FS:ERRNO's doc may then say every FS throw states its reason. Depends: the fs.f reasons commit (kwtvkvrokuvs) landing. Claim: unassigned.
