---
title: Probe a screened union by its meet where master scans it per row
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T17:28:56.943776+01:00"
---

Problem: PS-2 and SQ-8 (test/sparql/corpus) read 1,139,680 and 4,292,450 rows on the plain fixture (grown 148M and a timeout) where master's plan scans a union arm per outer row (Seq Scan on q, loops=1033); a lateral screen whose every arm probes an index by the meet read 89,980 and 149,975. The same form timed out JM-1, where master hashes the union once (17,028,647 rows), so srf2 writes every screen's meets outside. Hunts: /tmp/carl-srca, /tmp/carl-srf. Tender's checklist confirmation (CONFIRMED, its LATER union joined to the bound ?g inside a FILTER NOT EXISTS) reads every zen:written-by and zen:status fact of the base: 107-275 ms at a tenth of prod1's volume, linear in the base, past Zen's 5 s limit on prod1 (lot 8800090 answers 504); writing the match inside each branch as a CROSS JOIN LATERAL took it to 2.5 ms with the same answers, but changed 58 corpus statements, some worse (a branch behind an OFFSET 0 fence re-run per row; a constant already pushed) (/tmp/kzi/bidq, /tmp/kzi/lateral, Habu change kvmzmqrt). Acceptance: a rule that puts the meet inside only where it pays; PS-2 and SQ-8 at or under those rows, no corpus statement worse on plain or grown; Tender's CONFIRMED (/tmp/kzi/bidq/confirmed.rq) a corpus statement, its plan an index probe per ?g. Depends: none (rxwnvtvv, unlanded since 2026-12-12, only where the rule needs it). Claim: agent=kevin workspace=.jj-ws.noindex/kevin-lateral.
