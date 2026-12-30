---
title: Lend a bound namespace name in XML
status: open
priority: 3
issue-type: task
created-at: "2026-12-30T04:33:31.357472+01:00"
---

Problem: XML:URI and XML:ATTR-URI (src/lib/xml/state.f URI-STATE, ATTR-URI-STATE) append the whole name to the caller's vector at every call: under one 400 KB name each element costs 148,000 instructions. Zen works around it with bindings of its own (its src/document/opc.f SCOPE-*, src/document/xlsx.f X-SCOPE). Acceptance: every element and attribute under a binding costs its own name alone, whatever the name's length; Zen's copies can go. A word that lends the name is a new public one, so its name is Joel's. Depends: none. Claim: unassigned.
