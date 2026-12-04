---
title: Hold as many descriptors as the hard limit allows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T18:56:05.803821+01:00"
closed-at: "2026-12-04T19:53:33.227854+01:00"
---

Problem: no Habu program raises its soft RLIMIT_NOFILE, so a server started from a shell or a systemd unit without LimitNOFILE stops at 1024 descriptors (EMFILE), though its hard limit is far higher; only test/gate-pool.f raises its own (FD-LIMIT:RAISE-ALL, a test library). Acceptance: a Habu program on Linux or macOS starts with its soft open-file limit at its hard one (macOS: at most OS-LIMIT:CEILING); a child it spawns starts at the soft limit the program itself started with unless its request sets OPEN-FILES-LIMIT; an HTTP server under ulimit -Sn 1024 holds 2000 connections; gate-pool's own raise and saved limit go. Depends: none. Claim: unassigned.
