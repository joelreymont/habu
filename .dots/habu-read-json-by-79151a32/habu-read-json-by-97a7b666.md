---
title: Read JSON by value in the remaining library users
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:11:34.958669+01:00"
---

Problem: the parent's acceptance search still finds token-reader use in libraries no child covers: src/lib/sparql/store.f (259 lines), src/lib/browser/clearance.f (69), chrome.f (38) and chrome-test.f (22), src/lib/secret/azure.f (10), src/lib/net/test-issuer-test.f, web-session-test.f, oauth-link-test.f, and test/diag-json-escape.f, file-objects.f, heap.f, diag-position-test.f, test/wasm (2026-12-18 count). Acceptance: each parses its bytes once with JSON:PARSE and reads values; the parent's search finds none of them; src/lib/json/read.f's own test and what MCP:ADD-TOOL bodies take (a public row consumers call, the parent's minimum rule) stay; the suites covering each pass. Depends: none. Claim: unassigned.
