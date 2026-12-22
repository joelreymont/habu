---
title: "Read a transaction's own pages in place from the spill"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:59:21.203737+01:00"
---

Problem (carl, Zen import on the mapped spill): 17.5% of the import's time is copy-forward, 56% of it copies of 512-byte pages for lookups of pages the transaction itself wrote (/tmp/carl-habu-speed.md item 2, ~310 s of a full import, estimate). Acceptance: such lookups read the mapped spill in place, no copy, measured on carl's rig (/tmp/carl-impfast), no slower elsewhere. Depends: the mapped spill's landing. Claim: unassigned.
