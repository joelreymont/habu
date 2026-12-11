---
title: "Charge a box's quotation only what it is handed"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T00:17:13.253435+01:00"
---

Problem: a word whose input is a box holding a quotation (e.g. qfbox<[ -- renders ]>) charges its caller with the facts that quotation's type states, through the call itself rather than through a copy, so model-safe programs d11/q01282 and d23/q00590 (the 9351 checker programs, /tmp/jb-hold/dumps) are rejected as on master. Acceptance: both accepted, the cause fixed where it lies; nothing rejected today that the model calls unsafe becomes accepted; the 9351 programs change verdict only toward the model, each message difference shown true. Depends: habu-keep-a-run-7527b078.
