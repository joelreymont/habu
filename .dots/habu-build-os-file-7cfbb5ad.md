---
title: Build os-file-map-test for macOS without a crash
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T13:08:29.723046+01:00"
---

Problem: bin/hb --load tools/hb-build.f -- --target macos-aarch64 test/os-file-map-test.f -o DIR/x segfaults (rc 139, a habu-crash register dump, no rejection) with master's sources; a file whose top level only calls -1 OS-FILE:CLOSE builds, so the trigger is narrower than a top-level FUNCTION: call (test/cross-engine-build.f says such a program is rejected). Acceptance: the cause found and fixed at it; the file builds for macos-aarch64 or is rejected with a stated reason; a test. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-maccrash.
