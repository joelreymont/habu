---
title: Draw generic quotation words and prompt steps in the facts property test
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:39:20.849945+01:00"
---

Problem: test/quotation-facts-test.f draws no word that runs or returns what its input returns, and no program run a token a step at the prompt; a parsing quotation ticked at the prompt and stored at a later step held an unsafe load the test did not find. Acceptance: the test draws generic words over quotations (`( [ -- a ] -- a )`, `( a [ a -- b ] -- b )`) inside helpers, and a prompt form of a drawn program, one token a step, that must get the definition form's answer; each addition is shown to find its defect on an engine that has it. Depends: none. Claim: unassigned.
