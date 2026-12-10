---
title: Start a loop on a copy of a quotation that is kept
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T13:05:56.752288+01:00"
---

Problem: a loop starts on the very term of a quotation the body has already kept, so a pass that carries one with more facts is rejected though the kept quotation is another value: with `TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE K0 [ -- ]`, `: Z ( -- ) [: ;] dup K0 ! 3 0 do drop [: parse-name drop ;] loop KP ! ;` is E-LOOP-CARRIED at `loop`, while the same body under `if` ... `then` loads (src/core/checker.f: the back edge flows into the start, and the start is the kept term). Acceptance: it loads, for do, ?do, begin until and begin while repeat; the form that stores the carried quotation in K0 inside the loop is still rejected; test/xt-effect-test.f holds both. docs/forth.md and the card, which say the pass is rejected where the start is kept, say where a pass keeps it. Depends: none. Claim: unassigned.
