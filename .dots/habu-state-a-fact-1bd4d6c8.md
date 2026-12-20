---
title: "State a fact a definition's body cannot derive"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:04:29.747044+01:00"
---

Problem: INTERPRETER:EVAL-FRAMED evaluates text (renders) but its body derives no statable fact, and a colon definition cannot state one (E-BAD-SIGNATURE at renders in its effect), so change zxrlxsky routes it through a private defer EVAL-RUN ( str -- renders ) that only ever holds EVAL-TEXT: a cell that works around a language limit (round-3 review). Acceptance: a definition states the facts its body cannot show (or the checker's axiom rows reach words after the kernel prefix), EVAL-FRAMED states renders directly, EVAL-RUN is deleted; tasking-threads F50/F52/F53 still reject for renders. Depends: change zxrlxsky landed. Claim: unassigned.
