---
title: Open a hashed or primitive source so nothing blocks it
status: open
priority: 2
issue-type: task
created-at: "2026-12-29T18:45:07.363629+01:00"
---

Problem: src/core/sha256.f:259 SHA256-FILE-IN (the build's source reads, tools/hb-build-core.f:531 SOURCE-READ; content keys, src/lib/content-key.f:73; and, through SHA256-FILE-HEX-IN, the seed's checks, tools/seed.f:88 SEED-VERIFY-SHA256) and src/habu/primitive-source.f:53 READ-FILE open a path with open-rd, which blocks for ever on a FIFO or a device put at the path, so a build or a primitive-source read waits for ever; READ-STAMPED in src/core/include.f is fixed by habu-open-a-src-7c406832 (open without waiting, then reject anything fstat does not read as a regular file before any read), these two are not. Acceptance: both open without waiting and reject a non-regular file before reading, with the error they answer for a missing file; a test puts a FIFO with no writer at the path and sees the rejection, not a hang. Depends: habu-open-a-src-7c406832 (its primitives). Claim: unassigned.
