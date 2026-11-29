---
title: "Compile over 400 sources of one table within 1 MiB"
status: open
priority: 2
issue-type: task
created-at: "2026-11-28T13:41:59.141797+01:00"
---

Problem: over descriptions of 400 sources of one table, each source's object a column or a constant, compiles of queries under 16,384 characters still map more than 1 MiB. A VALUES or IN list of 1,342 terms (16,376 characters) is accepted at 1,671,168 B; 509 `FILTER EXISTS{?s<urn:p:K>?t}` are rejected after 1,277,952 B; 509 one-source patterns `?s<urn:p:K>?t.` (7,940 characters) map 1,228,800 B; a UNION of 255 one-source groups and a path of 255 alternatives are rejected after 1,130,496 and 1,081,344 B. TEST-HEAVY checks one family at 400 sources. Acceptance: every compile of a query of up to 16,384 characters maps at most 1 MiB on a description with 400 sources on one table, which TEST-HEAVY checks, and statements are unchanged. Depends: none.
