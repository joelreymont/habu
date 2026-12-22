---
title: "Track any number of the checker's roots, arities and guard flags"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T20:07:31.316702+01:00"
---

Problem: src/core/checker.f:20340 NP-CAP 32 drops quantifier roots past 32 silently (NP-SEEN-ADD :20517), src/habu/verify-source.f:388 FLAG-CAP 8 forgets every guard flag past 8 (:4654), and src/core/type-family.f:4259 TFC-VAR-CAP 26 dies INTERNAL on a wider construct (:4274, :4295) though :4257 says the registry may hold wider schemas: a verdict can change at a count. Census: /tmp/jerry-bugs/caps-A.md (2026-12-22). Acceptance: none of the three remains; each holds any count; a test at a count past each old cap gives the verdict it gives below it. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-checker
