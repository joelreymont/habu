---
title: "Bind a ticked word's fresh inputs when it executes"
status: open
priority: 2
issue-type: task
created-at: "2026-11-01T05:54:09.152330+02:00"
---

Problem: a direct call binds a callee's fresh input names to its arguments and renews its type variables (src/core/checker.f E-AK-BIND :14244, E-I-TV :14199), but executing a tick or literal does neither (TICK-QUOT :14833, EFF-QUOT :14815, QUOT-INST :5642), so sound programs are rejected. With `defer OWN ( -- matrix<space-global,fresh-region-a,f32,f32> )` and `defer MF ( matrix<space-global,fresh-region-b,f32,f32> -- matrix<space-global,fresh-region-b,f32,f32> )`, `: A ( -- ) OWN ['] MF execute drop ;` is E-RIGID-REGION-MISMATCH; `OWN MF drop` is admitted. With `: IDX ( x -- x ) ;`, `['] IDX dup 1 swap execute drop OWN swap execute drop` is E-MISMATCH. In reverse, a body that runs a declared `[ -- matrix<space-global,fresh-region-b,f32,f32> ]` input twice and uses both results as one region is admitted. Acceptance: a quotation's type is instantiated per execution as a direct call instantiates an effect, by the same code; settle first which variables are the quotation's own. test/rigid-region-suite.f shows both programs admitted, and a `[: RR-OWN swap RR-APPX ;]` or a ticked RR-GIVEX run twice into separate RR-MFRESH calls, the twice-run input rejected, and its present verdicts kept; docs/forth.md "Rigid host-allocation identity domains" states the rule. Depends: none. Claim: unassigned.
