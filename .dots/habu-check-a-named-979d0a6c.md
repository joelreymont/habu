---
title: "Check a named type's file is required like a word's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T21:26:57.528342+01:00"
---

Problem: the require check (src/core/requires.f CHECK, called by USE-CHECK at src/core/checker.f:19663) judges calls only; a type a file names in a FIELD, stack effect or local (`^JSON:writer`) resolves through any loaded file, so the file's verdict rests on other files' requires: a file that requires only src/lib/sparql/store.f and declares `FIELD w ^JSON:writer` passes `tools/check.f -- --verify-only`, and fails to load once store.f drops its json/write.f require. Acceptance: naming a type whose file the naming file does not require (and the boot prefix does not provide) is rejected E-UNREQUIRED on the load and by tools/check.f, with the help line a word gets; the Habu tree loads and its test suite passes. Depends: none.
