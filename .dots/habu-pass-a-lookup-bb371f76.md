---
title: "Pass a lookup's split through the binding horizon"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T21:26:05.081243+01:00"
---

Problem: under a binding horizon (verifier scopes), LIVE-BIND -> HORIZON-FIND -> HIDE-FIND -> HIDE-BEYOND? -> BOUND-BEYOND? (src/core/checker.f) splits the looked-up token again and runs HEAD-RECORD again in every round where scope-find bound a record, with the same answer, because HORIZON-FIND takes no answer (EXPORT-RESOLVE and EXPORT-CARRIES? call it too). Acceptance: HORIZON-FIND, HIDE-FIND, HIDE-BEYOND? and BOUND-BEYOND? take the split answer, the EXPORT words passing their own; a lookup under a horizon splits once; the 9351 programs identical. Depends: none.
