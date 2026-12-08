---
title: "Give back a long name's code bytes when a link throws"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-07T03:14:45.796440+02:00"
closed-at: "2026-12-08T10:02:40.901549+01:00"
close-reason: no one shown to meet it
---

Problem: if a build's first counted definition has a long name and its link throws after INTERPRETER:DEF-RECORD (src/habu/linker.f MAKE-DEF :4789, DEF-RECORD :4812) but before the record is counted (ndict-append), for example E-NPUB-ROOM from NPUB:IMPORT-PENDING, the name's bytes def-open wrote out of line (src/habu/prims.f:536-537) stay in hb's code arena after the build closes: FORGET-SPACE (src/habu/linker.f:5776) takes its floor from CODE-RECLAIM:FLOOR-FROM (src/habu/xref.f:716), which sees only counted records, a package record's REC-LOW (xref.f:692) is 0, and LINK-DEF (src/habu/linker.f:4868) leaves CP where it is: its catch clears the emitter, the shadow and the link state and rethrows. A compiled file avoids it because FRAME-ROLLBACK-CODE cuts CP (src/habu/interpreter.f:3105). Found by reading, not reproduced. The only known trigger is NPUB:IMPORT-PENDING's E-NPUB-ROOM (hb's code arena full), so a reproducer costs a nearly full arena. The leak matters only to a process that goes on building. Acceptance: reproduce first (a fixture whose first definition has a long name and whose link throws before the count); then LINK-DEF restores CP to its value before DEF-RECORD on such a throw, so hb's code arena after the failed build ends where it began. Depends: a cheap trigger, or a rework of the link's failure path. Claim: unassigned, owner carl.
