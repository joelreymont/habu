---
title: Draw member stores and prompt steps in the facts property test
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:39:20.849945+01:00"
---

Problem: test/quotation-facts-test.f draws helpers, cells and records but no store through a declared member, no word that runs or returns what its input returns, and no program run a token a step at the prompt; each of the three held an unsafe load the test did not find: a parsing quotation stored through a field typed `[ -- ]`, through a variant's or a record's pointer, or ticked at the prompt and stored at a later step. Acceptance: the test draws stores through a field, a nested record's field, a record's pointer, a variant's pointer and a record argument, by the word, a literal, a helper's result or a fetch; generic words over quotations (`( [ -- a ] -- a )`, `( a [ a -- b ] -- b )`) inside helpers; and a prompt form of a drawn program, one token a step, that must get the definition form's answer; each addition is shown to find its defect on an engine that has it. Depends: the flows feature ("Judge quotation facts along flows") on master. Claim: unassigned.
