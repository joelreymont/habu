---
title: "Judge a cell a catch's body overwrote stale after a fault"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T17:32:19.108961+01:00"
blocks:
  - habu-let-a-fault-bc6b868b
---

Problem: src/core/checker.f RSCATCH takes a cell the body of a catch consumed as the caller's own after the catch unless the body throws, but a stack overflow (102) or a memory fault (110) returns to the catch from anywhere in the body, when that cell may hold another value of another type: with DEEP a word that overflows, : H ( ^n -- ^n n ) [: drop 7 1 2 3 4 5 DEEP drop drop drop drop drop drop V ;] catch ; is certified and answers 7 as the pointer, and a read through it faults. Acceptance: after a catch no word reads a cell its body consumed, as after a body that throws at that point; H is rejected; a catch whose body leaves a cell alone still keeps it; docs/forth.md states the rule; a test shows each; Tender's and Zen's suites pass with the candidate before it is installed, since it rejects code the installed engine accepts. Depends: habu-let-a-fault-bc6b868b. Claim: unassigned.
