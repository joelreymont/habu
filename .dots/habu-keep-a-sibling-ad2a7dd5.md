---
title: "Keep a sibling OPTIONAL's state only to its fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:07:05.578431+01:00"
---

Problem: UNFRAMED? (src/lib/sparql/emit-item.f:1177-1179) leaves a SOLE-TRIPLE? OPTIONAL group without a frame, since its triple might stay unfolded; where the triple folds (ROW-TRIPLE none, GROUP's FOLD-ALL), about 1,970 bytes of fold state per OPTIONAL (its items vectors, TRIPLE-COLUMNS bindings, +INDEX-IN, COLLECTED, the relation record), none read after its OPTIONAL-ITEM returns, stays in the arena until the compile ends. Reproducer: HEAVY-OPT-SIBLING (src/lib/sparql/emit-test.f, family opt-sibling) peaks 393,216 bytes at k=60 and 688,128 at k=120. Acceptance: a folded sole-triple group's state ends with its OPTIONAL-ITEM; opt-sibling's peak falls at k=60 and k=120; no HEAVY-FAMILY accepted size goes down and none peaks higher at its accepted size, a family of unfolded OPTIONALs included; every corpus statement and emit-test statement is unchanged. Depends: none.
