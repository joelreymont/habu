---
title: Forget the dictionary records of undone programs
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T13:05:56.807243+01:00"
---

Problem: a test that loads and undoes many small programs in one engine (test/quotation-facts-test.f, test/xt-effect-test.f) gets slower with each, because what an undone program added to the dictionary records stays and later checks walk it. Acceptance: the structure that grows is named from a profile; the time of a check in the 3000th undone program equals that in the first. Depends: none. Claim: unassigned.
