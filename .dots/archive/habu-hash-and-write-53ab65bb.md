---
title: Hash and write the model journal from the pieces a call holds
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.540177+01:00"
closed-at: "2027-01-01T21:52:06.302537+01:00"
---

Problem (phil, Zen): src/lib/net/model.f:2877 JOURNAL-DONE joins each open call's request to hash and write it for the journal: 12 MB resident with 393 pages of calls open. Acceptance: the journal entry is hashed and written from the pieces the call already holds, with no joined copy. Depends: none. Claim: unassigned.
