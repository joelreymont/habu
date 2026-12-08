---
title: Know which words act outside the process
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:27:54.709197+01:00"
---

Goal: the checker keeps, for every word, whether running it changes a file, a process or a signal or calls foreign code that its declaration does not call READ-ONLY (docs/architecture.md 'What acts'), so a check can load a program without doing any of it. Acceptance: FS:WRITE-ALL, PROCESS:SPAWN, a FUNCTION: word and a word that only names one of them in a tick or a literal have the fact; require, evaluate, type, FS:READ-ALL and every definer architecture.md names do not; loads and consumers are unchanged. No word reads the fact: hb --check's tests show it, so this lands with that dot. Depends: none. Claim: unassigned.
