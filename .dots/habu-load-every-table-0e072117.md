---
title: Load every table the corpus store reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:23:12.619862+01:00"
---

Problem: test/sparql/corpus/store.json maps urn:c to f.c and f.hc and urn:d to f.d joined to f.lk, but test/sparql/corpus/fixture.sql makes none of them, so the statements reading them (pd4-A, pd4-B, pd4-C, pd4-F2, pd4-F3, pd4-x1, pd4-x2) fail on both sides of tools/sparql-corpus.f's measure form and are never judged. Acceptance: fixture.sql makes and fills f.c, f.hc, f.d and f.lk with the columns the store reads, ids that f.id maps, and the indexes their reads use; every corpus statement that compiles runs on it (none fails for a missing relation). Depends: none. Claim: unassigned.
