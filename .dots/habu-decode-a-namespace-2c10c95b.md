---
title: Decode a namespace binding once in XML
status: active
priority: 3
issue-type: task
created-at: "2026-12-30T04:33:31.357472+01:00"
---

Problem: XML:URI, XML:ATTR-URI and XML:PREFIX-URI (src/lib/xml/state.f URI-INTO, src/lib/xml/names.f) check and decode the bound name again on every call, though the reader keeps each live binding in its scope storage: a 1.7 KB Word file with one 400 KB name and 4,000 elements cost its reader 23 G instructions. Zen works around it with bindings of its own (its src/document/opc.f SCOPE-*, src/document/xlsx.f X-SCOPE). Acceptance: a binding is decoded once and every element and attribute under it costs its own name alone; Zen's copies can go. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-xmlspeed.
