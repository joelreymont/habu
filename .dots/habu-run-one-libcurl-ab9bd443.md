---
title: Run one libcurl on every target
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:18:54.591448+01:00"
---

Windows loads the pinned curl-for-win 8.24.0 DLL (bootstrap.md:113); Linux loads the system libcurl (8.5.0 here). curl.f and curl-test.f encode 8.5: on a verified application-local 8.24.0 build (stuart's /tmp/stuart-oserrno, sha256 fc2186817a3966cc99567da5d7284bcd5ed0538d654a634f666ebeeeebe4b174) curl-test fails TEST-CR-END (8.24 ends a bare-CR header block with rc 8) and three tunnel checks (since 8.20 a refused or unanswered CONNECT is rc 7, not 56; a 407 CONNECT then shows a stale 111 through ERRNO-SETTLE's rc 7 rule). On 8.24 the start-of-transfer ERRNO-MARK is no longer needed, CONNECTION-READ's still is, and the mark reads a second reset as 0 when libcurl's own resend also resets. Windows curl-test is inferred to fail the same way today (not run). A Fable design for pinning 8.24 on Linux and targeting its behaviour is under way (stuart, 2026-12-20). Acceptance: every target loads one pinned libcurl, Habu refuses another version with a stated reason, curl.f's errno and rc rules and curl-test match it, and curl-test passes on Linux and on PULSAR.
