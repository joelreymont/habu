---
title: "Print a part's own package families unqualified in diagnostics"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:15:49.495006+01:00"
---

Problem: FAM-FOREIGN? (src/core/render.f:249) compares a family's package with the active package exactly, so a diagnostic inside a part (A:B) prints A's own families qualified as A:fam (inferred by lane jb-partscope, not reproduced). Acceptance: reproduce; inside a part, A's families print as inside A; a test. Depends: none. Claim: unassigned.
