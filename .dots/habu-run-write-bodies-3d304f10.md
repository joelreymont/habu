---
title: Run write bodies concurrently, checked at commit
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T08:40:30.471457+01:00"
---

Problem: Zen's writes run one body at a time under the turn. Design H3 in /tmp/carl-wcdz/design.md: an UPDATE-shaped word whose body runs on its own snapshot beside others, records the keys it read, and at commit (holding the turn) checks its reads against others' changes (H2's walker), merging by the smaller side, else reruns once holding the turn. Zen's measurement (carl, /tmp/carl-z0/r2.an): 301 of 343 overlapping writes from different requests conflict, all through the id counter (key 0); without it 80 remain, all in one store-wide set, plus one job's model steps in spend:calls:1; Zen moves ids to a process-wide counter and reshapes those sets before H3, so H3 pays. Acceptance: design first, after H1 and habu-write-a-store-17245cc1, which replaced H2; new public words to Joel. Depends: habu-write-a-store-17245cc1. Claim: unassigned.
