---
title: Check a does> definer that reads past its name
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:18:49.785289+01:00"
---

Problem: src/habu/verify-source.f CALL-ARM gives a does> definer (and one compiled into the engine) the learned or created arm, which reads only the name it makes, without asking whether the definer reads past it. `: NR2: ( -- ) create parse-name drop 0 c, does> ( -- ^u8 ) ;` then `NR2: RV-N {abc}` loads rc 0, but check.f --verify-only rejects it, E-UNDEFINED `{abc}`; a plain parser with no parses: row gets W-CHECK-STOPPED (forth-card.md section 3). Acceptance: such a definer with no parses: row gets the plain parser's verdict, or check.f reads its operands; the probe gets the load's verdict. Depends: none. Claim: unassigned.
