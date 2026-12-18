---
title: "Fill a quotation's record without reloading its locals' slots"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:30:58.608055+01:00"
---

Problem: a quotation's captured record is filled by loading each captured local from its slot and storing it again (ldr/str pairs) even where the local's value is in a register (seen in ORIENT-ADAPT, src/lib/predicates.f, while fixing its double argument stores). Acceptance: the cause named (the record fill reads slots, not the register cache); a captured local whose cell is in a register stores from it; a code-dump-arm64 check failing on master; the 9351 programs identical; the Zen load's instructions not higher. Depends: none. Claim: unassigned.
