---
title: "Start an unbound walk from its pairs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.231087+01:00"
---

Problem: a `p+` from no bound end reads every pair of p to find its seeds, then looks up each seed's first step by a fenced index probe (src/lib/sparql/emit-walk.f PAIR-SEEDS): 15,069 probes over 5,359 edges in Zen corpus query 1627, 5,359 of them for first steps the seeds' scan already read. Acceptance: such a walk starts from the pairs themselves, over one source or a union; ASK and LIMIT still stop after a few rows; answers unchanged and no Zen corpus query slower. Depends: none.
