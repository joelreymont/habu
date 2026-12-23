---
title: "Drain the PTY harness's output while it sends a line"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.243004+01:00"
---

Problem: src/lib/pty-harness.f SEND-LINE writes a whole line before reading any output; a terminal echoes each byte and holds about 20 KB of unread echo, so a line past that deadlocks the harness and its child (found pasting 64 KiB into the REPL). Acceptance: SEND-LINE of a 64 KiB line completes with the child echoing, and test/repl-line-rollback.f's long case sends it with one SEND-LINE. Depends: none. Claim: unassigned.
