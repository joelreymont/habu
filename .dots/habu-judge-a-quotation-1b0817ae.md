---
title: Judge a quotation slot by what its callee does
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:44:15.031962+01:00"
---

Problem: a word that only runs its two quotations is taken to keep the second once the first is kept: with TYPED-VARIABLE KV [ -- ] and : RUN2 ( [ -- ] [ -- ] -- ) FL @ IF swap THEN execute execute ; the body {: own :} own KV ! [: parse-name drop ;] own RUN2 is E-MISMATCH 'kept here', and loads with RUN2's arguments swapped (src/core/checker.f QUOT-PAIR-AS). Acceptance: it loads, also where the first is a literal; a quotation the callee stores, or returns to a caller that stores it, is still judged by the place that keeps it. Depends: none. Claim: unassigned.
