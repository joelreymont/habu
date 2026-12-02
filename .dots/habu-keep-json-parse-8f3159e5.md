---
title: Keep JSON parse scratch across parses
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:35:40.456622+01:00"
---

Problem: src/lib/json/read.f makes and frees six key vectors per parse (KEYS-OPEN), about 13% of a small document's parse after 9036ecc1, and CLASSES (514 cells) is zeroed by calloc on every parse. Acceptance: a parser's key storage is made once and reused; the 1e6-parse benchmark of /tmp/jerry-kai/eff-run-report.md finding 7 measured before and after. Depends: none. Claim: unassigned.
