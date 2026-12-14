---
title: Say what to change in an unmodeled-immediate rejection
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T14:41:41.932242+01:00"
---

Problem: the help of every IMM-WRITES rejection (E-UNMODELED-IMMEDIATE, src/core/render.f IMM-MESSAGE/IMM-HELP) reads "write those tokens in the definition, or build the word with define-word", where "those tokens" refers to nothing in the message, and it never offers the plainest fix, dropping `immediate` from the word. Seen in test/diag-position-test.f's TEST-IMM-OPAQUE and TEST-IMM-CALLS-DEFERRED. Acceptance: the help names what to change in terms the message has already introduced (the immediate word and the definition it runs in) and offers dropping `immediate`; the diag-position tests pin the new text; every other message unchanged on the 9351 programs. Depends: none.
