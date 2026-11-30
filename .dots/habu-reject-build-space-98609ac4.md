---
title: Reject build-space bytes stored past here
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T17:29:49.918303+01:00"
---

Problem: a compile that stores bytes past HERE without ALLOT leaves them in the cold build's space, while a warm build that reuses that file's object starts the next file over zero bytes there (src/habu/linker.f LINK-EXTENTS relies on the space past DP reading zero), so a later ALLOT that reads them differs between cold and warm builds. Seen by reading (lane Z2, zero-buffer dot 3f57b1ad); not yet reproduced. Acceptance: a reproducer (file A stores past HERE, file B ALLOTs and prints the bytes) either shows cold and warm agree, or the build rejects A's store at A's end, naming A's file and line, and cold and warm then agree. Depends: none. Claim: unassigned.
