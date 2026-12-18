---
title: "Bound signature-nesting's cost cases by counted work, not time"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T18:44:09.796324+01:00"
---

Problem: test/signature-nesting.f's cost cases (F111 'a call or run of a chain's last two copies checks 256 levels within 5 times 64', F141 'a root check ... adds under a tenth') judge WORK (near :163-171), which on a host without a CPU performance counter (pulsar's WSL2) falls back to one sample of thread CPU time; a 10% bound on that flakes (failed once in three runs alone, and in the full x86-64 suite on pulsar, 2026-12-18 baseline /tmp/jerry-bugs/x86base). Acceptance: the cases bound a deterministic count of the checker's work (a step counter the checker keeps, or exact instruction counts where a counter exists) so they pass or fail the same on every host; test/AGENTS.md's rule on clocks kept. Depends: none.
