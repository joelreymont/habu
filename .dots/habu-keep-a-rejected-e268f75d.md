---
title: Keep a rejected cross-build from leaking its temp directory
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T14:01:00.249207+01:00"
---

Problem: cross-building test/os-file-map-test.f (a file whose top level makes a temp dir) for macos-aarch64 is rejected E-TARGET-WORD FSTAT, then hb-build's exit cleanup reports a second E-TARGET-WORD STAT-AT placed at tools/hb-build.f:33 and 'cleanup at exit threw 70: cannot remove …/habu-os-file-map-*', leaving the directory behind (found by the errno-cell lane). Acceptance: a rejected cross-build states one rejection at the program's own line and leaves no temp directory; a test. Depends: none. Claim: unassigned.
