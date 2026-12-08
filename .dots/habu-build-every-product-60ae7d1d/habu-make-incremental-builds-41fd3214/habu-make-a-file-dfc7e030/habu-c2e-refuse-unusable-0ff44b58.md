---
title: "C2e: reject unusable facts by name"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T20:16:59.627133+02:00"
closed-at: "2026-12-08T10:02:40.854896+01:00"
close-reason: no one shown to meet it
---

Problem: facts the checker cannot use stop a check without an error code, or surface later as another error. An offset outside DATA ends the process with "checker: facts text outside DATA", naming no word (src/core/checker.f FACTS@ :3379); a text that does not say what the checker proved ends it with a sentence (src/core/check-hook.f FACTS-DIE :148). An effect the text cannot say is only a warning: `: MKQ [: 1 >r 5 throw ;] ; : USE ( -- ) MKQ drop ;` gives W-EFFECT-NOT-RECORDED at MKQ and then E-UNDEFINED at USE's MKQ, a word that exists. Acceptance: a check that meets unusable facts stops with a coded error that names the word and the cause: an offset outside DATA, a text that does not parse, a text that differs from the proof, a record from below the build's first, a record of another layout, and, in a program the linker wrote, a called record with no text; a call of a word whose effect was not recorded, such as a quotation whose return row holds cells (src/core/render.f QRET-NAME :654), says that and not E-UNDEFINED; a test shows each. MKQ itself loads once habu-type-a-diverging-f9e3faa9 lands, so its test needs another such effect. Depends: none. Claim: unassigned.
