---
title: "Hold a statement's SQL in fewer bytes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:23:54.219132+01:00"
---

Problem: a statement holding 4 KiB of text or more still holds up to 7 bytes for each byte of its SQL text. Measured at the heavy families' peaks (src/lib/sparql/emit-test.f TEST-HEAVY): 2 own rows 39312 bytes for 5416 of text (rels 18944 in 592, tails 8192, text chunks 12032 of which 6610 unused tail), count 25160 for 4159 (rels 9056, tails 3648, chunks 12288 in 7 chunks with 8129 unused), 400 sources exists-nested 43000 for 10174 (958 leaf rels of 32 bytes holding about 10.6 bytes of text each, chunks 12288). The bytes beyond the text are leaf rels whose record outweighs their text (src/lib/sparql/statement.f STRUCTURE rel) and the unused tails of 4 KiB text chunks (statement.f CHUNK-BYTES). Acceptance: every heavy family whose statement holds at least 4 KiB of text holds at most 2.0 bytes per byte of that text once the statement is complete (a shared rel counted once), with every compile's SQL unchanged. Depends: none. Claim: unassigned.
