---
title: Cut a T0 slot store no load reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.900666+01:00"
---

Problem: src/habu/t0-place.f CUT-UNREAD cuts stores per slot, not per store: a slot that one load reads keeps every store to it, including stores no load can read (one overwritten before any load, or made after the last). Acceptance: a store that no load can read is cut on every target; no load reads a cut store. Depends: none. Claim: unassigned.
