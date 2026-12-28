---
title: Rest an embedding call that timed out
status: open
priority: 2
issue-type: task
created-at: "2026-12-28T15:37:00.452873+01:00"
---

Problem: a model call whose reply misses its time limit throws E-TIMEOUT, which CLEARS? (src/lib/net/model.f:5922) does not count, so nothing sends it again. For a chat call that is right: the send may have been billed, and a resend pays twice. An embedding has no effect to repeat, and its caller loses far more: Zen's reasoning embeds the text of a model's `search` move on the task's own call (zen src/get.f SEARCH-STEP), so one slow embedding fails a whole answering task for good, with every model step already paid for. Zen's embedding worker treats the same code as an outage and pauses (zen src/embedding-worker.f:250). prod1's limit for an embedding is 600 s, so it takes a provider that accepts a request and stays silent for ten minutes. Not seen yet; found by the review of every machine's error handling (Tender-review-each-machine-92fbb723).
Acceptance: an embed call that timed out rests and is sent again as a lost transfer is; a chat, count or compaction call that timed out still ends at once.
Depends: a TLC run, since spec/ModelCall.tla says a timed-out send never rests (ModelCall-m-timeout.cfg is this very change as a mutant) and knows no embed kind.
Claim: unassigned.
