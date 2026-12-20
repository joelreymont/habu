---
title: Drop PIN-OWN from OPEN-READ
status: open
priority: 3
issue-type: task
created-at: "2026-12-20T20:48:27.071889+01:00"
---

Problem: since ADMIT-ROOT bounds its root read by the record's root (Habu 'Bound a root read by the record's own root'), every local open attaches its pages file's shared map in that read, so PIN-OWN in generated OPEN-READ (src/lib/db.f PIN-OWN, called from OPEN-READ) only REACHes a map already attached and covering the handle's end; on Windows FILE-MAP answers NULL-PTR only for a pages file shorter than one page, where the root read fails first. Acceptance: OPEN-READ calls no PIN-OWN and PIN-OWN is deleted, with lean-habu's render, proofs, pins and the root-cells fixture moved; the db tests pass. Depends: none. Claim: unassigned.
