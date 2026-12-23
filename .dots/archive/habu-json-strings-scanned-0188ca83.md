---
title: JSON strings scanned eight bytes at a time
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T19:28:22.950328+01:00"
closed-at: "2026-12-23T20:45:07.000000+01:00"
close-reason: "Scan JSON strings eight bytes at a time"
---

Problem: Habu's JSON reader steps over a string's bytes one at a time; eight at a time measured 3.8 times faster, and it runs under Zen's store writer (carl, /tmp/carl-jerry-json/README.md). Acceptance: the string scan reads a word at a time with the same results; carl's benchmark shows the gain. Depends: none. Claim: unassigned.
