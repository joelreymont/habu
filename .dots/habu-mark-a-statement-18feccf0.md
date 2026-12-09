---
title: "Mark a statement's parameters without a re-lex"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:51:06.648251+01:00"
---

Problem: MARK-PARAMETERS (src/lib/sparql/emit.f) lexes the whole written statement to learn which $k it reads: 60,601 bytes for tools/sparql-profile.f star60, 51,595 for ctes30, 33,072 for uni240, per compile. A need record per $k reference, carried by COPY-IN and marked by MARK-NEEDS, removes the lex but raised 33 emit-test peaks (typed digest in 655,360 to 1,048,576 bytes) and lowered two accepted limits (empty branches 1568 to 1462). Acceptance: no lex of the written statement to mark parameters; same SQL for every statement; no peak up and no accepted limit down. Depends: none.
