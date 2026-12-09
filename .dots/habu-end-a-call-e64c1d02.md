---
title: End a call whose variable meets two quotation literals
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:18:09.138360+01:00"
---

Problem: a call variable meeting [: dup T1 ;] and [: dup T2 ;] (T2's input states renders, T1's not) restarts without end; master hangs too. Acceptance: such loads end with the same answer in every argument order; a test holds it. Depends: none. Claim: unassigned.
