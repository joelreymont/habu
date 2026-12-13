---
title: Classify a token by table, not by comparing spellings in turn
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:56:58.420579+01:00"
---

Problem: STR:= is 1.83% of tenderd's cycles (1.80% instructions): CF-CODE (src/core/checker.f near :30583) compares each token against 24 spellings in sequence (0.50%), DO-TOK1 against its keyword chain (0.21%), and LOC-REF? scans the locals linearly (0.23%); the same classification runs on every token (/tmp/jb-real3/out). Acceptance: each of these classifies a token with one lookup (a table keyed by the spelling, or the bound record's kind) instead of a chain of compares; the Zen, tender and tenderd loads' instructions fall by about their shares; every verdict and message unchanged on the 9351 checker programs; stage 3 = stage 4; the nine suites pass. Depends: none.
