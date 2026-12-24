---
title: Match a log line without trying every star
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T07:25:25.621224+01:00"
---

Problem: the model tests' line matcher (src/lib/net/model-test.f PATTERN-LEN) tries every place for every `*`, so a pattern with a run of stars, as OpenAI's masked key, spins for minutes; the stand-in masks with dots to avoid it. Acceptance: a pattern with twenty stars against a line that does not match answers at once, and the stand-in's text is OpenAI's own again. Depends: none. Claim: unassigned.
