---
title: "Read a program's bytes before choosing its engine root"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T07:16:20.593438+01:00"
---

Problem: since lwkkzokp ('Read a command's sources from its engine's tree'), COMMAND? (src/core/include.f) opens the program file and reads its first 2 bytes to see a #! before the loader reads it, because the engine root is needed first (main.f:214 RUN-FILE -> include.f:2823 RUN-PROGRAM -> :2829 FILE-ID -> :1507 ENGINE$ -> ENGINE-INIT -> ENGINE-FIND -> COMMAND?; the loader reads at :2833 LOAD-UNIT). On macOS, opening /dev/stdin or /dev/fd/N duplicates the descriptor, so that read moves the shared position and the loader then reads 2 bytes short and rejects the program as changed while read (status 74), e.g. hb /dev/stdin under a zsh heredoc (rv-hbcmd-report.md finding 4, maki tim/.out/lane, 2026-12-12; inferred, no macOS host). Acceptance: the program file is read once, its #! taken from those bytes, and hb /dev/stdin from a regular file runs on macOS with and without #!. Depends: lwkkzokp landing. Claim: unassigned.
