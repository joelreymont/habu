---
title: "Specify the collector's machine in TLA+"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T08:53:48.195010+01:00"
---

Problem: src/lib/db.f GC-WORK is a named machine (maintaining, collecting, waiting, stopping; inputs the GC-SIGNAL request flag GC-DUE? takes, a timeout, stop) whose inputs come from other tasks (writers' GC-SIGNAL, STOP-GC), and Habu's AGENTS.md says a machine that coordinates tasks has a TLA+ spec TLC checks; spec/ has none (Db.tla leaves GC estimates out; DbTurn models only the turn) (rv-gcwake-report.md finding 6, Maki tim/.out/lane). Maki's start will run the collector (storeport-design.md D9). Acceptance: spec/DbCollector.tla (or a named section of Db.tla) models the flag, the park and stop, with invariants that no request is lost and stop ends every state, a mutant failing each; TLC passes with norbert's yes. Depends: Habu change sooqkxzz (the flag). Claim: tim (Maki lead).
