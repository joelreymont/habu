---
title: "Merge aot-shifted-bytes' builds"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T17:29:37.793917+01:00"
---

Problem: test/aot-shifted-bytes.f is the run's second serial chain, 51 CPU-s over 15 subjects in about 40 builds; OPTION-, DEFER- and SEMAPHORE-CASE each build and run a program that succeeds. Acceptance: the cases that build and run successfully share one program; each subject's failure is still caught (a mutant per merged case); the file's CPU time drops. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/aot-merge.
