---
title: Find what copies an arena per token in a long definition
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T15:43:31.373134+01:00"
---

Problem: in one long colon definition ARENA-FRESH-COPY costs about 2.2k user instructions per body token, about 9% of the checker's 24k per token, and its total doubles with the body's length (231 calls, 4.45M instructions at about 2000 tokens; 8.75M at 4000), while a source of many short definitions makes the same 231 calls (measured on master 8d6f7971, /tmp/jb-pertok: syn/*.f, counts.txt); its callers are not identified. Acceptance: the callers and why each copy grows with the definition's length shown with exact counts; the copy bounded by what the step needs at its cause, if it can be, so the per-token cost of a long definition no longer grows with its length; every verdict and message unchanged on the 9351 programs; the Zen load not above master; the nine suites pass. Depends: none.
