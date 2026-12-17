---
title: Count what calling small words costs the Zen load
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:51:27.273068+01:00"
---

Problem: tier 0 compiles a call and, where the callee makes a frame, its setup for every word that is not a copy word, so factoring a predicate out costs every caller: RELEASE through the new FREED added 1.87M instructions on the Zen load (about 8.4 a call over 204726 calls, change ynsnoxxp), T-STORE through UNSTALED-STORE 776K (change ykwrkyln). Acceptance: exact counts on the Zen load of the instructions spent on call, return, frame setup and argument shuffling for words whose bodies are at most a few instructions, per word for the top 40, and what copying their bodies at the call would save; the dot then states the change or is dropped. Depends: none.
