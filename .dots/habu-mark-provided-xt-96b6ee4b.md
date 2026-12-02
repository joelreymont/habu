---
title: "Mark PROVIDED-XT:CHILD-RUN as rendering"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T14:58:32.089267+01:00"
---

Problem: CHILD-RUN (src/habu/interpreter.f:2699) defines a word, but unlike ITEM-RUN, DEFINE-RUN and VARIABLE-RUN it carries no CTL-RENDERS axiom (src/core/checker.f NORET-AXIOMS), so an immediate reaching it through arena.f:29, sumtype.f:1553-1562 or workspace.f:86-88 is not judged as rendering. Acceptance: CHILD-RUN carries CTL-RENDERS; an immediate calling a CHILD-RUN definer is rejected with E-UNMODELED-IMMEDIATE; the build and its suites stay green. Depends: none.
