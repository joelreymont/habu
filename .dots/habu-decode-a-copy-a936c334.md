---
title: "Decode a copy word's steps once per mention"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T11:28:15.225474+01:00"
---

Problem: replaying copy words costs the Zen load's own compile work: reading the steps 22.5M (STEP-NEXT and LEB decode, about 100 instructions a step), the replay loop 19.2M with GIVEN-AGAIN? rescanning the remaining steps on every call (149 instructions a call), measured after change kxlmwqrmqrrz (/tmp/jb-gb). Acceptance: a mention decodes its record's steps once and GIVEN-AGAIN? answers without rescanning (linear in the steps); the 9351 programs identical; engines byte-identical; the Zen load's instructions lower. Depends: none.
