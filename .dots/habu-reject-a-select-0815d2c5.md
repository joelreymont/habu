---
title: Reject a SELECT past its expression cap without extra work
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:52:12.484452+01:00"
---

Problem: the same query at 600 expressions is rejected at expression 508 after 6,104 lookups, against 3,561 for the accepted 507; every size past 507 makes the same 6,104 (hunt rse, /tmp/carl-rse/sweep2.out); why the rejection path does 1.7 times the largest accepted compile's work is not known. Acceptance: the cause named; a compile rejected at the cap makes no more lookups or instructions than the largest accepted one; the rejection text unchanged. Depends: none.
