---
title: "Save a record's flow graph, not path summaries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:40:56.194551+01:00"
---

Problem: a record saves one flow with one owner per path between its numbered places, while rule C needs two premises at once (the owner may run; the handed value has facts), so a charge whose premises reach the caller separately or over a later hop can be lost; and the place of an input the callee only runs is an INPUTS-APART copy with no flows. Acceptance: a record saves the walk's flows and the quotation terms they join (hidden terms numbered after the places), an instance replays them, the stand-in owner form is gone, and the quotation-facts property (P1, and P4: a helper and its body inline give one answer) holds with helpers that hand one input to another, directly and through another helper. Depends: none. Claim: unassigned.
