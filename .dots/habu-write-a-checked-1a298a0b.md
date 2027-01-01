---
title: "Write a checked program's die text and its own error output as JSON"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T18:58:40.252213+01:00"
---

Problem: under hb --check --json two kinds of line on standard error are not JSON. A program's die with a text is written raw by the kernel (DIE-TEXT in src/habu/habu1.f and src/habu/kernel-x64.f), and a program's own write to descriptor 2 goes through as its bytes. A reader of the records has to skip lines it cannot parse. Likely one change: under a check descriptor 2 is the null device as 0 and 1 are, the records go to the kept copy of standard error, and the kernel's fault and die writers read that descriptor from a cell. Acceptance: every line hb --check --json writes to standard error is one JSON object, for a program that dies with a text of two lines and for one that writes to descriptor 2; a check without the flag and a program run without --check cost no more instructions. Depends: none. Claim: unassigned.
