---
title: Report a call of a withheld word as its cause
status: closed
priority: 2
issue-type: task
created-at: "2026-12-13T17:56:07.265617+01:00"
closed-at: "2026-12-13T18:30:40.210144+01:00"
---

Problem: in a check of several errors, a word whose body calls a rejected word is withheld with no message (src/habu/interpreter.f DEF-END, E-COMP-RECOVERY), and a definer's call of it (FSM:DEFINE through EFFECT:CALL, interpreter.f ITEM-RUN) or an EXPORT of it (src/core/checker.f EXPORT-MISS) then reports it as undefined, though only the rejected word is wrong: Tender's check under c5dbd8fe reported TRAIL-START, FIRST and LAST-REQUEST! undefined (cut-down cases /tmp/phil-silent/cut/). Acceptance: such a call or export reports nothing beyond the rejected word's own error; a word that is truly undefined still reports E-UNDEFINED; test/check-run-test.f fails without the change. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/phil-cascade
