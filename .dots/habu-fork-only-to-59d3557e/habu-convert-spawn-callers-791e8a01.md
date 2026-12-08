---
title: Convert spawn callers to SPAWN requests
status: closed
priority: 1
issue-type: task
created-at: "2026-10-28T20:27:02.244427+02:00"
closed-at: "2026-12-08T10:02:41.972510+01:00"
close-reason: no one shown to meet it
blocks:
  - habu-spawn-through-a-6227aeda
---

Fork-to-exec lane 1c: the 96 Habu call sites fill a SPAWN request; then the 17 PROC-SPAWN-* words and four PROC-CWD spawn words are deleted (hard cutover). Client callers (etch 1, maki 5, tender 1, zen 5) are their owners' to convert after it lands; installs never wait. Claim: unassigned.

This lane removes two defects, so neither gets its own fix. (1) pty-harness.f OPEN-SLAVE opens the slave without close-on-exec and outside FD-LOCK, so a concurrent fork inherits it. Once every child is a spawn that closes the fds past its map (1b C2), the leak cannot happen. Check that OPEN-SLAVE needs no lock after lane 6. (2) src/lib/process-pty-io.f stages each PTY spawn in one process-wide set of scratch cells (:30-46: the path, the mode, the pid and the fd ends) that no lock guards, so two tasks spawning PTY children at once overwrite each other's. The PTY target moves to spawn-fds (design item 4), where each spawn is a request of its own and the cells go.
