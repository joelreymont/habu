---
title: "Run locate's test with TMPDIR inside another repository"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:38:54.793644+01:00"
---

Problem: the locate test fails when TMPDIR lies inside any jj repository (a Maki lane, 2026-12-17: TMPDIR under a symlink into maki's tree), though test/AGENTS.md asks only that a run's TMPDIR be outside the checkout. Acceptance: the test passes with TMPDIR inside another repository, or test/AGENTS.md states the wider rule and the test runner checks it with a named reason. Depends: none. Claim: unassigned.
