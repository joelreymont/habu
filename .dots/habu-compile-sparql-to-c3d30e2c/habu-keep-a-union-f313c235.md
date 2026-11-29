---
title: "Compile over 400 sources of one table within 1 MiB"
status: open
priority: 2
issue-type: task
created-at: "2026-11-28T13:41:59.141797+01:00"
---

Problem: over descriptions of 400 sources of one table, some compiles still map more than 1 MiB. `SELECT * WHERE{?s?p?o.?s?p?o.}` is rejected after 1,425,408 B (PRUNE's class-pair memo). `SELECT * WHERE{?s<urn:p:0>?t. ... ?s<urn:p:399>?t.}` (6,306 characters) is accepted at 5,210,112 B when each source's object is a constant (PRUNE's per-site class counts), and rejected after 1,277,952 B on emit-test's HEAVY-SOURCES. TEST-HEAVY checks one family at 400 sources. Acceptance: every compile of a query of up to 16,384 characters maps at most 1 MiB on a description with 400 sources on one table, which TEST-HEAVY checks, and statements are unchanged. Depends: none.
