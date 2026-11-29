---
title: "Compile over 400 sources of one table within 1 MiB"
status: open
priority: 2
issue-type: task
created-at: "2026-11-28T13:41:59.141797+01:00"
---

Problem: `SELECT * WHERE{?s<urn:seed>?x.?s?p?o}` over a description of 400 sources of one table maps 1,392,640 B: the description takes 1,025 B per source and DISTRIBUTE's work records 774 B per branch, all live at once. Acceptance: every compile of a query of up to 16,384 characters maps at most 1 MiB on a description with 400 sources on one table, which TEST-HEAVY checks, and statements are unchanged. Depends: none.
