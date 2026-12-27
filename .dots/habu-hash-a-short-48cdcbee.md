---
title: Hash a short text without byte copies
status: open
priority: 3
issue-type: task
created-at: "2026-12-27T16:20:28.035209+01:00"
---

Problem: SHA-256 of a text of up to 55 bytes costs about 1,600 instructions, of which compressing its one block is about 330; the rest copies and pads the block byte by byte (ZFILL, BMOVE, SHA-PAD, src/core/sha256.f). Zen hashes a node's key at each look-up of it, on its branch smaller (measured there over 10,415 keys of at most 25 bytes: /tmp/carl-wave/report-sameids3.md). Acceptance: such a text's digest costs under 700 instructions, longer texts and files no more than now, the SHA-256 test vectors of lengths 0 to 130 as before. Depends: none. Claim: unassigned.
