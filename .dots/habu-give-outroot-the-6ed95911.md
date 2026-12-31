---
title: "Give OutRoot the end file's lock"
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T18:39:54.039238+01:00"
---

Problem: spec/OutRoot.tla's OneWait and its text in spec/README.md say only Enter waits, but WRITE-CHANGED (tools/hb-build-core.f) now waits for the end file's directory lock. Acceptance: the model holds that lock and its wait, and TLC, asked for through norbert, passes. Depends: none. Claim: unassigned.
