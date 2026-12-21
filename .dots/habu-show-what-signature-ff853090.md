---
title: "Show what signature-nesting's unsigned twins case guards"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T07:48:28.065725+01:00"
---

Problem: test/signature-nesting.f's unsigned twins case (bound 4, 2.78x on counted steps since 2f341e0f) failed under none of three regressions tried in src/core/render.f: RQ-KEY off, the RQ-AGAIN? memo off, and a linear RPT-FIND scan (a table scan the resolution-step counter does not see). A cost case earns its place only when some regression it names fails it (test/AGENTS.md). Acceptance: the case names the regression it guards and a demonstration fails it on counted steps, or the case is deleted with the reason in the commit. Depends: none. Claim: unassigned.
