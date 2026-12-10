---
title: Load the simple case folding table without interpreting each entry
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:40:12.405128+01:00"
---

Problem: src/lib/date.f now requires unicode/simple-fold-data.f, which builds its 1484 entries by 1484 interpreted F, calls at load, adding about 8 ms of CPU to every program that loads log.f (review of ddd0f6d6, perf stat -r 40); regex.f pays the same. The cause is how tools/unicode/case-generate.f writes the table. Acceptance: the generator writes the table so loading it costs no measurable time beside log.f alone, measured the same way; the date and regex suites pass. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/fold-load.
