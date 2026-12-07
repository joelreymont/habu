---
title: One definition for the engine constants the checker reads
status: open
priority: 2
issue-type: task
created-at: "2026-10-08T10:58:28.859923+02:00"
---

Problem: the checker keeps its own copies of the dictionary record's layout, because the file that defines it loads later. `2 constant CK-REC-FLAGS-SLOT` and `3 constant CK-REC-NAME-SLOT` (src/core/checker.f:3291-3292) repeat XREF-FLAGS-SLOT and XREF-NAME-SLOT (src/habu/xref.f:13-14), and CK-REC-PRIVATE-SLOT (:3290) states a third slot by number; a change to the record that misses one makes the checker read the wrong cell. Decision (Joel): the kernel is the words compiled before the checker runs, so constants moved ahead of the checker are kernel words whose type is declared at their definition. Acceptance: the record's layout is defined once, in a file src/habu/boot-files.f loads before src/core/checker.f; the checker, xref.f and the engine name those constants and the CK-REC copies are gone; the engine rebuilds itself and the suites pass. It is also settled whether the checker's own walk of the `using` list and package records repeats the engine's lookup; if it does, that is filed as its own dot. Depends: habu-take-a-word-01856558. Claim: unassigned.
