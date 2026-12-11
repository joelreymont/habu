---
title: "Keep a sibling OPTIONAL's state only to its fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:07:05.578431+01:00"
---

Problem: a level of sibling OPTIONALs keeps every item's state until its one FOLD-ALL: KEEP-SPREADS (emit-fold.f) 328 bytes, TRIPLE-COLUMNS bindings 288, GROUP's OPTIONAL-ITEM 304 per OPTIONAL, plus CLAUSE-COL reads (37 KB) and MEET-AT copies (52 KB) at 120; with the fence copies, a sibling OPTIONAL costs about 5.8 KB against nested's 3 KB, and the chain form of nested OPTIONALs (dot habu-measure-what-a-198ed289) inherits it (983,040 against 753,664 at 120). Acceptance: a sibling OPTIONAL's compile memory grows no faster than a nested one's; statements identical; no accepted maximum down. Depends: habu-size-a-fence-03431267, habu-give-back-a-afd0eedc.
