---
title: Check an immediate that uses a made word
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:25.635006+01:00"
---

Problem: hb --check judges three things unlike the load after a skipped definer made a word: an immediate that postpones or calls it, used in a later body, is E-MISMATCH where the load says E-UNMODELED-IMMEDIATE; keep-call after it marks the definition before; EXPORT of it leaves its short name free for a duplicate, and one that shadows a global inside a package takes the global. Acceptance: a program of each gets the load's verdict. Depends: none. Claim: unassigned.
