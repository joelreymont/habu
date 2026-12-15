---
title: Write V2 Edm.Byte and SByte as JSON numbers
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:01:56.453495+01:00"
---

Problem: ODATA:WIRE-ENTITY writes every V2 Edm.Byte member as a JSON string (src/lib/odata/response.f near :1621, KIND-VALUE's byte arm; rule at src/lib/odata.f near :128-130 and response.f near :20-23), and SAP S/4HANA Cloud's Gateway refuses it with 400 'Failed to read property' (API_QUALITYINFORECORD_SRV, API_INSPECTIONPLAN_SRV), while it reads and writes Byte as a JSON number itself; every sapd write of a V2 entity with a Byte member fails (mark, spark:/tmp/mark-habu-byte/habu-v2-byte.md, reproducer byte-repro.f). Acceptance: V2 Edm.Byte and Edm.SByte go out as JSON numbers, as Int16 and Int32 do; reading a V2 Byte or SByte accepts the number SAP sends; the rule comments say so; mark's reproducer prints bare numbers; a test in the odata suite fails on master; the odata suites and file-objects pass. Depends: none.
