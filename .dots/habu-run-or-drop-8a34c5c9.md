---
title: Run or drop the switched-off arena cases
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:17:07.171582+01:00"
---

Problem: the block at the end of src/lib/arena-test.f that holds EDGE-SIZES is switched off, and one of its lines expects a request for 0 bytes to throw, which answers a block since 4f9dae03535a. A test nothing runs goes wrong unseen. Acceptance: each case of the block runs on the targets it holds for and states what the arena does, or is deleted. Depends: none. Claim: unassigned.
