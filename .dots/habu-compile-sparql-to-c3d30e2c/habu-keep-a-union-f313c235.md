---
title: Compile over 400 sources of one table within 1 MiB
status: closed
priority: 2
issue-type: task
created-at: "2026-11-28T13:41:59.141797+01:00"
closed-at: "2026-12-01T00:26:54.740865+01:00"
---

Problem: over descriptions of 400 sources of one table whose objects are columns, a VALUES or IN list of 1,000 to 1,342 terms (up to 16,380 characters) is accepted at 1,196,032 to 1,671,168 B; at the 16,384-character limit, 509 one-source patterns peak at 983,040 B and 509 `FILTER EXISTS{?s<urn:p:K>?t}` at 966,656 B, one arena step below 1 MiB. TEST-HEAVY checks one family at 400 sources. Acceptance: every compile of a query of up to 16,384 characters maps at most 1 MiB on a description with 400 sources on one table, which TEST-HEAVY checks, and statements are unchanged. Depends: none.
