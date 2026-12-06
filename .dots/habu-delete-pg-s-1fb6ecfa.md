---
title: "Delete PG's public words no program calls"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:21:37.742270+01:00"
---

Problem: PG:BY-ID has no caller outside src/lib/pg-rows.f and its test in any repository on spark or neubau (rg -i, 2026-12-07), and PG:COL-TEXT, COL-TEXT? and READ-RESET had none either; other public words of src/lib/pg.f, pg-rows.f and pg-pool.f may be the same. Joel 2026-11-11: uncalled public words are deleted. Acceptance: every public word of package PG checked by rg -i --no-ignore against every repository that loads Habu on spark and neubau (zen, tender, maki, SAP, kai, omabox; Etch is out of scope, Joel 2026-11-13); each with no caller outside PG and its tests deleted with its tests; the PG tests pass against a private cluster. Depends: habu-grow-pg-s-2fa90213. Claim: unassigned.
