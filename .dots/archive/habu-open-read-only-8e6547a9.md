---
title: Open read-only files close-on-exec
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.748190+01:00"
closed-at: "2026-12-24T21:39:10.085419+01:00"
---

Problem: open-rd opens with flags 0 on Linux and macOS (src/os/linux-x86-64/sys.f:241-248, linux-aarch64/sys.f:124-126, macos-aarch64/sys.f:119-120), so every child process inherits its descriptors; the path-resolution fix must hold root directories open with it. Acceptance: open-rd's descriptors are close-on-exec on every POSIX target; a child started after an open-rd sees none. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cloexec.
