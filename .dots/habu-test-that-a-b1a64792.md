---
title: Settle whether a waiting twin pair needs making
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T23:12:28.340293+01:00"
---
Problem: src/core/checker.f's header rests the twin rule's soundness on TWINS-OPEN making a waiting twin pair when either copy opens, yet with that make removed no verdict changes in about 23,500 programs (the 9351 checker programs, the nine checker suites, ~14,200 probes in /tmp/jb-twinmake covering local readers, renders, stored, kept and returned copies, callee records, joins, loops, type variables); only which of two true rejection reasons is reported changes (/tmp/jerry-bugs/twin-make-test.diff, and d23/q00220's found: line). /tmp/jb-twinmake/pe/g1.f suggests copies of one source are linked through the source's shared variables without any twin pair. Acceptance: either a program whose verdict depends on the make, kept as a test in test/checker-soundness-suite.f, or a reviewed argument that none can (what links copies of one source), followed by deleting the make and every piece of the twin machinery only it needs, and the header corrected. Depends: none.
