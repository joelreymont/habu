---
title: Write only valid UTF-8 in JSON rejection packets
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:01.731347+01:00"
---

Problem: src/core/rejection.f JSON-ESCAPE$ (:281-284) and JSON-CHAR (:289-291) write bytes above 0x7F raw, so a --json-errors packet whose source line holds byte 0xE9 is not JSON and Habu's own reader rejects it (src/lib/json/read.f:723). Acceptance: every ill-formed UTF-8 subpart in a packet string becomes one U+FFFD (Unicode 3.9 maximal subparts), well-formed sequences pass unchanged; test/diag-json-escape.f covers lone, truncated, overlong, surrogate and out-of-range sequences. Depends: none.
