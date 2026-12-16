---
title: Decide whether OLDR-GEN belongs in scratch
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T01:50:59.673921+01:00"
---

Problem: OLDR-GEN (src/core/checker.f near :11952) is a plain variable while the other walk generations (TWALK-GEN near :2383, NW-GEN near :5089) are scratch; if an engine image can hold a value of it that depends on the process, a warm build could differ from a cold one (AGENTS.md). Acceptance: the reason from the code it cannot (written as its comment), or it moves into a scratch span with stage 3 = stage 4 and a warm build byte-identical to a cold one. Depends: none.
