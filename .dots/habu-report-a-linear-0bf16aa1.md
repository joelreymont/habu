---
title: Report a linear taint before what it causes
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T07:37:50.794093+01:00"
---

Problem: since 028c9fbe a loan callback that drops or copies its view is answered with an underflow or scope escape its caller cannot fix, because LIN-TAINT-HIT? runs only after a step succeeds. Acceptance: such callbacks answer E-LINEAR-DROP or E-LINEAR-COPY pinned at the word; every program's acceptance unchanged; whole suite passes. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-taint-first (commit 02e754d6, ready to land).
