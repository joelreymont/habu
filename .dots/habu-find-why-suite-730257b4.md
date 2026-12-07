---
title: Find why suite rows stall with no CPU under load
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:08:52.405357+01:00"
---

Problem: in the suite run on master c1c0fddc (spark, load about 36, run in one 64G scope), 20 rows waited 13 to 44 s using under a tenth of that in CPU in one stretch of the run (dictionary-zero 13846 ms with 0 ms CPU, type-ctor 15023 ms with 30 ms, process-tasks 20923 ms with 1040 ms; /tmp/jerry-kai/batch2/suite.log WAIT lines). The stall made process-tasks fail and is not explained. Acceptance: the cause named from evidence (what each stalled row's process was doing or waiting on), fixed where it lies in Habu, or sent to its owner with a reproducer if it lies outside. Depends: none. Claim: unassigned.
