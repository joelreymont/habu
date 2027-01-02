---
title: "Stop a document's check when it changes"
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T09:34:20.930031+01:00"
---

Problem: the language server waits for the check under way (tools/lsp-core.f header; tools/check-verify-core.f CHECK-RUN runs the process to its end), and a check runs the document's top-level code, so a document that does not end, or fills memory, leaves the server deaf to every document and request until the deadline, 60 s. Acceptance: while a check runs the server goes on reading its input; a change to the document, its close, a request to shut down or the end of the input stops that check at once, and another document's requests are answered; the exchange is one state machine in one file. Depends: habu-check-an-open-b3db30df. Claim: unassigned.
