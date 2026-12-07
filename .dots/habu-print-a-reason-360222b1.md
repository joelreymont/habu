---
title: "Match E-LOCAL-ESCAPE, not its prose, in tests"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T09:25:46.217346+02:00"
---

Problem: every rejection now prints its code first (`error[E-…]`), but 19 lines of tests still match the sentence "a quotation that reads a local would outlive it" instead of E-LOCAL-ESCAPE, so a better wording breaks them and another rejection with that wording passes them: test/c2-memory-rejections.f:38 and test/engine-suite.f:1045, 1049, 1053, 1057, 1061, 1065, 1215, 1219, 1223, 1227, 1231, 1244, 1248, 1252, 1269, 1273, 1277 and 1281. The text they search already holds the code (test/engine-suite.f:1036 matches E-BAD-LOCAL-SHAPE in it). Acceptance: each of these lines matches E-LOCAL-ESCAPE, and both suites pass; the sentence itself is matched in one test at most, the one that tests its wording. Depends: none. Claim: unassigned.
