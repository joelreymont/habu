---
title: Compile a 16K union with a long IN in 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T20:33:13.940645+01:00"
---

Problem: SELECT * WHERE { { ?s <urn:a> ?x1 . … ?s <urn:a> ?x200 . ?s <urn:b> ?z FILTER (?z IN (?z × 3300)) } UNION { ?s <urn:b> ?z } } (13,669 characters) is rejected on master: expected a query that compiles in at most 1 MiB; at 2,400 occurrences it peaks near 999,424 bytes. Acceptance: that shape compiles in at most 1 MiB up to 16,384 characters, with a test of its largest form; answers unchanged. Depends: none. Claim: unassigned.
