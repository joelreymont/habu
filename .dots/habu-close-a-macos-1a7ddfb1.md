---
title: "Close a macOS spawn-io child's unplaced fds"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.774029+01:00"
---

Problem: on macOS spawn-io hands the child every fd that is not close-on-exec: SPAWN-DARWIN-STDIO-ACTIONS (src/habu/habu1.f:1080-1086) touches only stdio and the attributes set only POSIX_SPAWN_SETPGROUP (:1104-1106), while Linux closes every fd above 2 but the exec-failure pipe's (LINUX-SPAWN-CLOSE-REST). POSIX_SPAWN_CLOEXEC_DEFAULT alone would also close an inherited (-1) stdio fd. Acceptance: a macOS spawn-io child holds only its stdio and the pipe's write end; the engine suite's spawn-io descriptor case passes on macOS. Depends: a macOS host. Claim: unassigned.
