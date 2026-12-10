---
title: Split CHECK into one package per concern
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:19:51.641217+01:00"
---

Problem: Joel 2026-12-10 (via norbert): a package that is several modules is split by its owner into one package per concern, each in its own file, the cuts read from WHERE's call graph (a concern's words call each other far more than the rest). src/core/checker.f's checker is the largest Habu example (31,948 lines). Acceptance: the concerns named from the call graph, one package per concern in its own file, no behaviour change, the suite passing before and after. Depends: habu-add-locate-and-82fa0da7, habu-fail-the-suite-3ef51319. Claim: unassigned.
