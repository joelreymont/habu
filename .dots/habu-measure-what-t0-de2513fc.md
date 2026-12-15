---
title: Measure what T0 pays to call a word with a quotation
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T10:32:38.151976+01:00"
---

Problem: T0 inlines only straight-line copy words (src/habu/t0.f near :2625); a word that takes a quotation and loops is a real call with its arguments pushed and locals bound, and the quotation it runs is called through execute, so a shared helper parameterised by a compare cost the Zen load 0.047% against each memo's own loop (habu-share-one-chained-467d7409, /tmp/jb-chain). Every higher-order library word (VEC:EACH and its kind) pays this per call. Acceptance: the share of the Zen load's instructions spent passing and calling quotation literals into such words, counted exactly (docs/debugging.md "Timing a change"); if it is 1% or more, a design for T0 to specialise a call whose quotation is a literal, else this dot closes with the number. Depends: none.
