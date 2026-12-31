---
title: Start a child with a signal mask it is given
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T18:50:05.644438+01:00"
---

Problem: a spawn request cannot set the child's signal mask: SPAWN-ABI:BLOCKED (src/habu/habu1.f:640) only adds to the caller's. A supervisor that blocks its signals before the spawn hands the child the blocked ones: Dotfiles' .agents/bin/work-admit.f has to block after it, so a Ctrl-C between the two reaches the command twice, and a signal its caller had blocked is unblocked in it. pthread_sigmask is also bound privately in two Habu files and in that program. Acceptance: a program starts a child whose mask is exactly the set it names, and blocks or restores its own, through one public word each; norbert's program uses them. Depends: none; a new public name goes to Joel first. Claim: unassigned.
