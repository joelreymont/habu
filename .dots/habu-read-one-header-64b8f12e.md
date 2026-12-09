---
title: Read one header of a curl reply
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:56:16.112854+01:00"
---

Problem: sapd reads SAP's x-csrf-token reply header before a POST on the same handle; CURL:HEADERS gives only the whole final block (src/lib/net/curl.f HEADERS). Acceptance: a public word appends a named header's value from an idle handle's final block, case-insensitive, repeated lines joined; curl-test.f holds it. Depends: none. Claim: unassigned.
