---
title: Hand a model journal's reply in a vector
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T20:08:46.950612+01:00"
---

Problem: MODEL:JOURNAL! (src/lib/net/model.f) hands the saved reply to its caller's quotation as BUF's header ( n str ^n -- bool ), so a caller must write it with src/lib/byte-buffer.f. It is the last use of that package in Tender (src/admission-store.f); Zen's src/model-step.f calls it too. Joel, 2026-11-19: "you should switch to new vector and json packages and drop buffers". Acceptance: the quotation takes ^VEC:vector<u8>, which it empties and fills; model-test and agent-test pass; Zen's and Tender's callers follow with the install that carries it. Depends: none. Claim: unassigned.
