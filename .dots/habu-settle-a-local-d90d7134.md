---
title: Settle a local item outside define-word
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:33:07.289070+01:00"
---

Problem: LOCAL-UNBUILT (src/habu/interpreter.f) rejects a local item when define-word did not open the definition, and no test reaches it: other rejections answer first. Acceptance: a program that meets the record is a case of test/build-items.f, or the word is deleted and every way in still ends in a rejection. Depends: none. Claim: unassigned.
