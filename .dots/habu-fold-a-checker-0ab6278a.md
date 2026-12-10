---
title: "Fold a checker symbol's name once"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:27:45.456437+01:00"
---

Problem: src/core/checker.f HIDX-H+ lower-cases every byte of a name on every hash and SYM-MATCH? compares with STR:=CI, so SYM-FIND folds case on every lookup, about 7.6M of 412M added cycles on a 172-word stub; SYM-COPY-FOLD, despite its name, does not fold. Acceptance: a name is folded once when interned and a query once, lookups answer the same on Habu's suites, and no word's name says what it does not do; a 172-word stub's load measured before and after. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/sym-fold.
