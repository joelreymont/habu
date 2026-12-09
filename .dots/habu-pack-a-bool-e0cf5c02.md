---
title: Pack a bool field into a byte
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T19:06:35.811031+01:00"
---

Problem: docs/forth.md:629-633 gives a FIELD of u8, char, u16 or u32 its bytes and every other field whole cells, so a bool field takes 8 bytes; src/lib/sparql/emit-plan.f condition (sql ^rel, digest n, term bool) is 24 bytes and adding FIELD probe bool and FIELD row u32 makes it 40, which moves emit-test's exists-optional-filters 1 MiB limit from 70 to 65. A program states types, never widths the language knows (Joel 2026-11-11), so a u8 flag is not the fix. Acceptance: a bool field takes one byte, read and written by its ordinary checked operations, @ and ! of a whole record included; every test's results unchanged; no compile peak up and no accepted limit down; that condition record with probe bool and row u32 is 24 bytes. Depends: none. Claim: unassigned.
