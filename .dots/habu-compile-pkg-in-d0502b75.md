---
title: "Test [package] in a body outside any package"
status: open
priority: 2
issue-type: task
created-at: "2026-11-03T10:05:54.405572+02:00"
---

Problem: no test covers `[package]` in a colon body outside any package. `: X ( -- ) [package] type ; X cr` prints an empty line, as docs/forth.md "Packages" says (the open package's name, empty outside one), but test/policy/package-literal.f has only a body inside a package, and test/source-root-test.f:355 only the top-level form. The body's literal is compiled by its own path (src/core/checker.f PKG-LIT-TOK :26150), which has failed on the empty name before. Acceptance: a test compiles a word outside any package whose body is `[package]`, runs it and finds a string of length 0. Depends: none. Claim: unassigned.
