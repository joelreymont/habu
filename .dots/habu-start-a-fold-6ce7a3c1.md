---
title: "Start a fold's run from a VALUES an IN keeps"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T04:30:51.478267+01:00"
---

Problem: src/lib/sparql/emit-item.f BLOCK-BINDS? keeps an opening VALUES as a trailing ?v IN (terms) when the triples right after it read its variable; an IN gives the fold no given end (emit-fold.f header, ENDS, GIVEN-END?), so the run starts elsewhere and the triple reading the variable can sit fenced in a LATERAL past WIDEST-WINDOW, the IN written after it: the slow stale-of plan of dot habu-let-a-one-e42e7ffa, back for a spelling with the variable read in the first block (review of change tlwrtvvm, F1). Deleting BLOCK-BINDS? loses compile-time shortcuts the IN form gives (emit-test.f disjoint shapes WHERE false, string digest match, guarded entries limited, members a column cannot hold dropped) and the compile of a VALUES of 2481 terms. Acceptance: that spelling compiles so its run starts at the variable's readers, none fenced; the shortcut tests and the 2481-term case unchanged; a test of the spelling that fails before. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hfold.
