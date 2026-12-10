---
title: "SOURCE-ROOT:NAMED answers in a built program"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T09:55:46.554841+01:00"
---

Problem: src/core/include.f NAMED's comment says a built program, which takes no roots, gets an empty text and false, but a stripped build of code that reaches NAMED at run time fails: E-CANNOT-RUN-STRIPPED, `scope-find` calls `bare-scope-find` (Tender's scripts/build, 2026-12-10, a probe whose MAIN calls ZEN-ROOT:ROOT$). Acceptance: a built program calling NAMED gets an empty text and false, as the comment says; a test builds such a program and runs it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/named-built.
