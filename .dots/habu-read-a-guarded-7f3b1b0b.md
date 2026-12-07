---
title: Read a guarded value one way
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:12:52.684655+01:00"
---

Problem: once dot 6a945dde's lane lands, a guarded value is read two ways that write the same text through +SLOT-SQL: a single slot through GUARDED-SQL and the PLAN-GUARDS lookup (GUARD-OF, +OPEN-GUARD, +BARE in src/lib/sparql), a spread's part through part-source's guarded arm (PART-SLOT, +PART-GUARD, +BARE-PART). Acceptance: single slots read through the slot form; PLAN-GUARDS and the words only it needs are deleted; statements byte-identical over the corpus; no compile peak higher. Depends: 6a945dde. Claim: unassigned.
