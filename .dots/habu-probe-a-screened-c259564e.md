---
title: Probe a screened union by its meet where master scans it per row
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T17:28:56.943776+01:00"
---

Problem: PS-2 and SQ-8 (test/sparql/corpus) read 1,139,680 and 4,292,450 rows on the plain fixture (grown 148M and a timeout) where master's plan scans a union arm per outer row (Seq Scan on q, loops=1033); a lateral screen whose every arm probes an index by the meet read 89,980 and 149,975. The same form timed out JM-1, where master hashes the union once (17,028,647 rows), so srf2 writes every screen's meets outside. Hunts: /tmp/carl-srca, /tmp/carl-srf. Acceptance: a rule that puts the meet inside only where it pays; PS-2 and SQ-8 at or under those rows, no corpus statement worse on plain or grown. Depends: rxwnvtvv (Screen a union inside an EXISTS or MINUS) landed.
