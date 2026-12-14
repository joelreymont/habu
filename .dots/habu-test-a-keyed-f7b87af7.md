---
title: "Test a keyed SPARQL read's source rows inside its fence"
status: active
priority: 2
issue-type: task
created-at: "2026-12-14T20:30:58.969292+01:00"
---

Problem: since 801f0e33 (Read a SPARQL rows source by its key), +KEYED-READ (src/lib/sparql/emit-triple.f:1065-1083, rule at store.f:52-53) fences F by its key alone and tests the source's where column (c) outside the OFFSET 0 fence, so a source whose rows test narrows the key read cannot use its index: Zen's urn:zen:history reads every statement of the subject through quad_equal instead of quad_inactive (s,p,id) WHERE retracted; Zen test/sparql.f's HIST bound fails (317 -> 554 pages at double size; cb9017fa reads 81 -> 84). Bisect and plans: /tmp/kzi/shunt/report.md. Acceptance: c is tested inside the fence beside the key, the scope test d stays outside (93f4fc9a), store.f's rule says so; a Habu test fails without it; Zen sparql.f passes on an engine built with it. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hkey.
