---
title: Fork only to exec
status: open
priority: 1
issue-type: task
created-at: "2026-10-28T19:04:35.597440+02:00"
---

Goal: Habu forks only to exec (Joel; "Delete it", 2026-12-09): a child that goes on running Habu after a fork in a process with threads is outside what POSIX supports. Problem: no library or test makes one any more, but the `fork` primitive does (src/habu/prims.f:602; habu1.f's FORK and FORK-COPY; src/os/linux-x86-64/rows.f; macho.f's import), with what serves it (REGION-ALIAS's note in layout.f, K-SHARED in src/habu/memory-profiler.f, test/fixtures/memory-profile/shared.f). Acceptance: the primitive, its no-return axiom in src/core/checker.f and all that serves only it are gone; docs/bootstrap.md "Staged hosts" says an axiom goes in a commit before its primitive; once an engine with this change is installed on every host, the empty src/lib/fork-child.f goes too. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-forkgone.
