---
title: "Give a facts read's guest back the split cells"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:39:35.965825+01:00"
---

Problem: a facts read's guest contract (src/core/check-walk.f, the guest paragraph before GUEST-PARSER) promises to give back the parser's and recorder's cells the caller may hold, but GUEST-PARSER and GUEST-POINTERS omit the qualified-name split cells CHECKER-QA, QU, TA, TU and CHECKER-QBAD-TOK (src/core/checker.f), which a facts read overwrites; EXPORT-SYM works around it by re-scanning and LIVE-BIND relies on CK-REC-BIND's own split (found by the design of dot habu-bind-a-call-cfa8f362). Acceptance: the guest saves and restores the split cells, the re-scan in EXPORT-SYM goes, with a test whose split read after a facts read was wrong before (or the reason none can be built); the 9351 programs identical. Depends: none.
