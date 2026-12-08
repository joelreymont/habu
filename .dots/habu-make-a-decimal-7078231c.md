---
title: Make a decimal from text in one word
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T20:07:08.125315+01:00"
---

Problem: kai makes a decimal from text with DECIMAL:NEW then DECIMAL:SET in about 12 private copies (kai src/pricing.f:609, delivery.f:261, buying.f:540, promise.f:93, sales.f:1503); kai's rules send generic parsing to Habu. Joel 2026-12-08 (interview): "DECIMAL:FROM" (OF is a keyword). Acceptance: src/lib/decimal.f has public DECIMAL:FROM ( str ^ALLOC:allocator -- ^number ), NEW then SET, throwing as SET does, with a test. Depends: none. Claim: unassigned.
