---
title: "Grow PG's registry and readers without a configured count"
status: open
priority: 2
issue-type: task
blocks:
  - habu-close-only-the-b8ed2ba8
created-at: "2026-12-04T14:50:04.019508+01:00"
---

Problem: src/lib/pg.f sizes its connection and result tables and reader arenas by PG:CONFIGURE and CONFIGURE-READERS (E-READERS, E-CAPACITY), and its process-wide generation runs out (NEXT-GENERATION, pg.f:825). Acceptance: the connection and result tables are ROWS tables; reader arenas belong to their task and are freed when it ends; PG:CONFIGURE, CONFIGURE-READERS and E-READERS deleted after the notice to Zen, Maki and Tender (43 call sites); PgRegistry, PgCancel and CopyExchangeFollows pass TLC; pg and pg-rows tests pass against a scratch cluster. Depends: phil's pool change luowprwo landed; Close only the GENIO open a handle names. Claim: unassigned.
