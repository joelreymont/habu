---
title: Add a JMESPATH package
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:12:23.261654+02:00"
---

Problem: Niwa's workflows map one step's result into the next step's arguments with JMESPath expressions ChatGPT writes (niwa docs/design.md 'Workflows'); Habu has no JMESPath. Acceptance: package JMESPATH compiles an expression, refusing an invalid one with a reason naming where it broke, and evaluates a compiled expression over a JSON:value, writing the result's JSON; every case of JMESPath's compliance suite (jmespath.py tests/compliance, MIT, 16 files, vendored with its licence) passes, results compared as JSON and errors by kind. Depends: none. Partial work: branch jmespath, commit bc768fbf, nine commits that squash into one before landing; before it lands, two review findings are fixed on it: search.f's ADD-CHILD holds a multi-hash's results back only when a key repeats, and one word in node.f marks a pair, replacing NODE-HIDDEN and compile.f's TAKE. Claim: unassigned.
