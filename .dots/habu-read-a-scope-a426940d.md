---
title: "Read a scope's SPARQL store description once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.610503+01:00"
---

Problem: every query asks PostgreSQL for the whole store description (Zen knowledge.sparql_request, 45.9 KB for sized-a; 1.6 ms in a warm session, 11-23 ms in a fresh one) and src/lib/sparql/store.f READ-IN parses, checks and sorts it (0.62 ms, 98,304 of the 163,840 bytes a small compile maps), though only its keys differ between queries of one scope; ten identical cols slots and repeated from and unscoped texts are half its bytes. Acceptance: a query of a scope already read reads and checks only what differs, measured end to end on Zen, answers unchanged. Depends: none.
