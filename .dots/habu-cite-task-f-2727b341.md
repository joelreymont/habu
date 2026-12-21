---
title: "Cite task.f's current lines in Agent.tla"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:31:39.668082+01:00"
---

Problem: spec/Agent.tla:52 cites task.f 1328-1343 and :62 cites 1292-1298, which no longer hold the words they name (norbert, spark:/tmp/norbert-tlc-park2.md 'Wrong citations already on master'); after the TaskPark change WAIT-UNTIL is at 2038, TASK-STOP-UNTIL 1937, HALT 1526, HALT-UNWIND 1482, TASK-WAKE 484, PAUSE 1494. Acceptance: each Agent.tla citation names the lines of the word it cites on master once the TaskPark chain lands. Depends: the TaskPark landing (roqrxttsywlw). Claim: unassigned.
