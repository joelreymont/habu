---
title: "Skip a dead type span and parses: word's text"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:46:46.155282+01:00"
---

Problem: on a dead path, a `[type] … ]` span, the operand of `[package]` and a call of an immediate word declared `parses:` still have their text read as tokens and bound as calls (src/core/check-walk.f DEAD-OPEN covers only `s"`, `."`, `[char]`, `[']`, `postpone`, `is`, `{:`, `construct` and `match`). Acceptance: each consumes its text on a dead path exactly as in live code, through the live readers, so a closer or an unknown word in the text is no rejection of its own and the path is one E-DEAD-CODE; a test holds each. Depends: 7ddcc6d5. Claim: unassigned.
