---
title: Fail the suite on a file that defines several packages
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:19:50.776482+01:00"
---

Problem: Joel 2026-12-10 (via norbert): one module per file; a Habu source file defines one package, and each repository's suite has a test, written in Habu, that fails otherwise, with one AGENTS.md line naming the rule and the test. 69 files under src/ and tools/ define several packages (src/core/checker.f 83, src/habu/layout.f 41, habu2.f 32, habu1.f 30, src/core/include.f 25). Acceptance: the test fails on a tracked src/ or tools/ .f file that defines more than one package; today's such files pass only through the test's list, each naming its split dot, a list that may only shrink; AGENTS.md has the line. Depends: none. Claim: unassigned.
