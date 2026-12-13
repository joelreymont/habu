---
title: "Measure the SPARQL corpus with its store's keys"
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T10:51:03.243593+01:00"
---

Problem: tools/sparql-corpus.f compiles each corpus statement with keys {} so no key-set member has a fan, and every decision the compiler takes from fans (a fetch, FETCH? and BOUND-BEFORE? in src/lib/sparql/emit-fold.f, its fence and its estimate) is never made on the corpus; a change to those decisions shows no plan change on plain or grown, so the measure cannot show it worse (found by the lane on dot habu-fetch-a-statement-f9b3491e). Acceptance: the corpus measure compiles with the keys of the fixture store it runs on (their fans counted as the server counts them), a fetch decision shows in its plan diff, and the plain and grown baselines are recorded again. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-corpuskeys.
