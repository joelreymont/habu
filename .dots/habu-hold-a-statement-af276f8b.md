---
title: "Hold a statement's SQL in fewer bytes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:23:54.219132+01:00"
---

Problem: a compiled statement holds about 2.5 bytes for each byte of its SQL: a rel record is 64 bytes, a piece 32, and the text chunks run 17% over the text they hold. A FILTER's condition of 28 bytes of text costs 128 bytes of rel and piece records (src/lib/sparql/emit-filter.f +TEST, src/lib/sparql/emit-plan.f +LISTED); emit-test's opt-exists nest holds 4.0 mapped bytes per SQL byte, its plain EXISTS nest 19. An EXISTS level is 319 bytes of SQL and needs at least one rel and one piece (96 bytes) besides its text and chunk tails, so 1.5 is below what any tree of linked levels holds. Acceptance: every heavy family's statement holds at most 2.0 bytes per byte of text it holds (a shared rel counted once) at its peak, with every compile's SQL unchanged. Depends: none. Claim: unassigned.
