---
title: "Bind a payloadless constructor to an untyped local"
status: open
priority: 2
issue-type: task
created-at: "2026-11-05T14:12:14.815066+02:00"
---

Problem: a local with no annotation cannot bind a payloadless constructor's value. With `require src/lib/adt/option.f`, `: VL1 ( -- option<n> ) OPTION:NONE {: r :} r ;` is rejected E-MISMATCH at `:}` (takes `a`, found `option<b>`), though the declared output settles the type and `{: r:option<n> :}` is admitted. docs/forth-card.md section 2 tells programs to bind multi-cell values whole as `{: p :}`. The value's argument is still open at the bind, so its width is unknown there (src/core/checker.f LOC-AS-BUNDLE? :22943). habu-a-dropped-bare-6d7bb8a7 (`OPTION:NONE drop`) shows the same open value met by a stack word. Acceptance: VL1 loads and returns the none, and the same body over an option of a two-cell structure keeps the cells beneath it at run time; a value whose argument nothing ever settles is rejected with a message that asks for the annotation; a linear payload in the same shape keeps its rejections; test/wide-typed-local-probe.f holds the cases. Depends: none. Claim: unassigned.
