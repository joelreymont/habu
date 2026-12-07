---
title: "Delete the split-str marker"
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T12:52:54.599921+02:00"
---

Problem: a file whose first line is `split-str` reads each `str` in the rows its tokens are checked against as `^u8 n`, so one spelling has two meanings in the tree, and a marked file's diagnostics print a `str` as `^u8 n`. Only under the marker, `: F ( ^u8 n -- ) {: a:str :} a 2drop ;` is E-MISMATCH at `:}`, although the rows call `str` and `^u8 n` one type there.

Still marked: src/core/sha256.f, src/lib/span.f, src/lib/process-tree.f and src/lib/c2-memory.f. The marker's code: src/core/checker.f:2013-2019, src/core/render.f:2013, src/habu/interpreter.f:1000 and src/habu/verify-source.f:4120. Its tests: test/split-str-test.f with its split-str-*.f subjects, and the cases that name it in test/gate-stdlib-cases.f, src/lib/ffi-test.f and test/fixtures/ffi-str-unmarked.f. Its docs: docs/forth-card.md:133-134 and docs/forth.md:1405-1409.

Acceptance: the four files are written on `str` and carry no marker, in any order; then the marker's code, tests and docs are deleted, so `split-str` is an undefined word; the full suite passes.

Depends: none. Claim: unassigned.
