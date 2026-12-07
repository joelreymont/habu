---
title: "Put Habu's global library words in packages"
status: open
priority: 2
issue-type: task
created-at: "2026-11-06T16:19:39.643658+02:00"
---

Problem: docs/design.md (:17) says every module has a real package, but six library files still define 95 words outside any package: src/lib/process-env.f 59, process-argv.f 14, memory.f 10, prelude.f 8 (`true`, `false`, `0<>`, `bool>n`, `U<`, `fdrop`, `fdup`, `fover`), string.f 2 (`BUFFER:`, `SCRATCH-BUFFER:`) and span.f 2 (`SPAN-BUFFER:`, `SPAN-CELLS:`). Each takes its name from every program that loads the file, and process-env.f's are mostly helpers of its own, such as PROC-ENV-SLOT; PROC-ENV-VEC-HAS-NAME? (:202) has no caller. Acceptance: every word those files define is in its subject's package, private unless another file calls it; a word meant to stay bare (the prelude's, and the definers a program runs at top level) is published from the package's `global` section, as src/lib/ffi-abi.f does; `option<a>` and `result<a,b>` stay global; words nothing calls are deleted; process-env.f's words share one package; Habu's callers move in the same change, and the programs that load these files are told the new names before the install; the moved files' tests pass, and no `: NAME` stands outside a package in them. Depends: none. Claim: unassigned.
