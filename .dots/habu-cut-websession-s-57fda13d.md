---
title: "Cut WebSession's runs to minutes"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T11:52:10.481464+01:00"
---

Problem: spec/WebSession.tla hard-codes three tasks and checks liveness under strong fairness on its 5.1M-state links cfg; README records no states or times for its 13 cfgs; six properties have no kept mutant and four only hand copies; three properties restate one guard; Woken and Relook split one lock hold of web-session.f. Joel 2026-12-18: 'the bare minimum needed!'; Fable review the same day (/tmp/stuart/signing-specs/review.md). Acceptance: Tasks a constant; safety on three tasks with task symmetry, liveness on two; the wake and wait mutants checked by the invariant 'waiters > 0 implies a task renews or resaves'; Woken/Relook one step; each hand copy a switch with a cfg or gone; guard restatements gone; README with each cfg's states; every run within 300 s after norbert's yes. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-wsess
