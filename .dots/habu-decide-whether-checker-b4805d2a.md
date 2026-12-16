---
title: Decide whether checker trials nest
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T02:06:58.333754+01:00"
---

Problem: TRIAL? (src/core/checker.f near :26609) saves the checker's state in single SV- slots (TRIAL-SAVE near :26540, TRIAL-REST near :26574, TRIAL-REST-SG), so a TRIAL? run inside another's body would overwrite the outer trial's saves and the outer take-back would restore the inner's state. TRIAL? is called from TRY-EFF (near :26621), near :30782, near :31214 and check-walk.f near :1197; whether any body reaches another TRIAL? is unknown. Acceptance: a throwaway depth counter over the 9351 programs and the Zen load says whether trials nest; if they do, the saves become per trial (a stack or locals) with a test whose verdict was wrong before; if no path can nest, the reason from the code as TRIAL?'s comment. Depends: none.
