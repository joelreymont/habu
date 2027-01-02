---
title: Check an open document with hb --check
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T08:46:37.335832+01:00"
closed-at: "2027-01-02T09:11:53.567085+01:00"
close-reason: "VERIFY-BYTES and VERIFY-BYTES-AT without a cursor run --check --json --overlay; lsp-test's top-level-effect publishes the load's rejection"
---

Problem: the language server checks an open document in a child that reads it with the second front end (tools/check-verify-core.f, src/habu/verify-source.f), which differs from the load where it guesses. Acceptance: VERIFY-BYTES runs the engine's --check --json --overlay on the document and the other open ones; a program the load rejects where the child was silent publishes the load's rejection at the load's place. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-lspcheck.
