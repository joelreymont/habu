---
title: Say why a stale cell leaves an effect unrecorded
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:47:21.111298+01:00"
---

Problem: src/core/render.f REC-REJECT-WHY and REC-REJECT-HELP (:3123-3145) answer every RQM cause other than rows and binders with the reason 'unmodeled type tag in inferred effect' and the help 'declare the stack effect after the name'. For a stale cell (render.f:672-676), as in `defer V-T ( -- n ) : WIDE [: V-T ;] catch ;`, that declaration is rejected E-STALE-READ, so the warning names the wrong cause and a fix that fails; other RQM setters (render.f :268, :330, :874, :962, :971-972, :1036) share the same wrong text. Acceptance: W-EFFECT-NOT-RECORDED names the cause that kept the effect from being said and a fix that works for that cause; the stale case gives E-STALE-READ's fix (render.f:1375); a test shows the stale case's reason and help. Depends: habu-name-rows-past-9961375c, habu-name-fresh-atoms-7d1aba5b (they rewrite the same reasons). Claim: unassigned.
