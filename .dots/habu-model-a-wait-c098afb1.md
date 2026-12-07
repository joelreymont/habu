---
title: Model a wait that throws in HttpServe
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:42:21.957942+01:00"
---

Problem: spec/HttpServe.tla has no transition for a wait that throws in idle or reading (the arm's allocation, AIO:POLL), and its header's list of ways a body ends (:27-28) leaves it out; src/lib/net/http.f SERVE-ONE-RUN ends such a connection with no answer and one fault line. Acceptance: the spec has that transition from idle and reading, ending the body with no answer, its invariants hold under TLC (run on neubau after norbert's yes), and the header lists it. Depends: habu-answer-no-500-6e7dd431. Claim: unassigned.
