---
title: Say why a local cannot hold an open-width value
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:27:26.242150+01:00"
---

Problem: a local over a value whose width a type variable leaves open is rejected by design (test/checker-soundness-suite.f OPEN-WIDTH-LOCALS), but the message reads `:}` takes option<a>; the stack holds option<a>, naming the same type twice and not the cause. Acceptance: the rejection says the local cannot hold a value of open width, names the variable that leaves it open and the fix (a concrete type in the effect, or take the value apart first), place and source line as every rejection; OPEN-WIDTH-LOCALS asserts the new text. Depends: none. Claim: unassigned.
