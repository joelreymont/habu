---
title: Close only the GENIO open a handle names
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T15:08:12.674174+01:00"
closed-at: "2026-12-06T20:38:29.429711+01:00"
---

Problem: GENIO's CLOSE checks a handle with ROW, then CLAIM-CLOSE swaps LIVE to CLOSING with no generation (src/lib/genio-core.f:161-162, :458-460); between the two another task can close the row, claim it again and fill it, and the first CLOSE then closes the new open's device. Acceptance: CLOSE compares the generation in the same atomic step that claims the close; a GenioRows property that fails on the two-step form passes TLC; a two-task test where a stale handle's CLOSE leaves the new open working; GENIO's rows are a ROWS table and its own chunk, free-stack and claim words are gone. Depends: none. Claim: unassigned.
