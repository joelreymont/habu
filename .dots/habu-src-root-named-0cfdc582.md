---
title: "SOURCE-ROOT path words work in a stripped program"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T09:55:46.554841+01:00"
---

Problem: a built program whose run calls SOURCE-ROOT:CWD$, SOURCE-INPUT:CANON or SOURCE-ROOT:CANON-OS fails with E-CANNOT-RUN-STRIPPED (`scope-find` calls `bare-scope-find`): TRY-CANON's and CANON-N's error-report path (PATH-PASS, PATH-DIE, LOADER-PATH-AT, LOADER-PLACE$, TOKEN-SPELLS?) calls SRCLOC:SPELLED, which looks names up in the dictionary a stripped program lacks. NAMED itself answers as its comment says. Acceptance: those words run in a built program and report their own errors there; a test builds such a program and runs it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/path-stripped.
