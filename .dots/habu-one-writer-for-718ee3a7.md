---
title: One writer for the unclosed-comment record
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:57:46.672756+01:00"
---

Problem: src/core/generated-declaration.f UNCLOSED (:561) writes E-UNTERMINATED-COMMENT's text a second time beside src/habu/interpreter.f's UNCLOSED, so the two can drift. Acceptance: one word writes that record and both the boot prefix and the interpreter call it; the record's bytes are unchanged. Depends: none. Claim: unassigned.
