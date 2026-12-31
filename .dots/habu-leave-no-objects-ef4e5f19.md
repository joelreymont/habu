---
title: "Leave no objects of a test's own sources"
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T14:48:16.258264+01:00"
---

Problem: a build in a test writes the objects of its temporary sources into the run's out root (test/gate-common-lib.f), under paths no later run has: 182 files, 9.7 MB for each full suite when the root outlives the run. Acceptance: a second full suite into the same root leaves it the size the first did. Depends: none. Claim: unassigned.
