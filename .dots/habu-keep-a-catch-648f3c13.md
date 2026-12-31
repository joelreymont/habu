---
title: "Keep a catch's success across a join"
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T14:48:16.347670+01:00"
---

Problem: a join of two paths drops the fact that a catch's code is 0 on one of them, so [: NK ;] catch TK @ if swap drop 3 swap then 0= if 1 + else drop 0 then is rejected, though the 0= branch is reached only where the cell is whole. Acceptance: it is accepted, and the same with the test reversed is rejected. Depends: none. Claim: unassigned.
