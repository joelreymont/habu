---
title: "Read a link's target with FS:READ-LINK"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:52:50.582229+01:00"
closed-at: "2026-12-03T21:11:40.102356+01:00"
---

Problem: kiba writes credentials through a symlinked live file (sw-io.f READ-LINK calls the readlink primitive); no FS word reads a link's target on any target. Acceptance: FS:READ-LINK ( str SPAN:span<u8> -- n ) (Joel 2026-12-03) beside FS:SYMLINK?: readlink on POSIX, the reparse point of a handle opened without following on Windows; tests on Linux and pulsar. Design /tmp/jerry-kai/kiba-design-out.md 3e. Depends: none. Claim: unassigned.
