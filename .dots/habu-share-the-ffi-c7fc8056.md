---
title: "Share the FFI thunks' busy-fault block"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.527797+01:00"
---

Problem: each of the five ffi-call thunks carries its own 504-byte busy-fault block (2,520 bytes per image), per /tmp/jerry-kai/eff-run-report.md finding 4. Acceptance: one routine the thunks call; empty-program size measured before/after. Depends: none. Claim: unassigned.
