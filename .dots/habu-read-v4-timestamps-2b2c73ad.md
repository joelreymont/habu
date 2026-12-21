---
title: Read V4 timestamps without seconds
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:34:17.724209+01:00"
---

Problem: OData V4's dateTimeOffsetValue makes seconds optional and WIRE-ENTITY (V4-STAMP?, src/lib/odata/response.f) accepts and sends 2026-12-14T10:00Z, but DATE:PARSE-INSTANT-MS requires :SS, so ODATA:OTHER-VALUE? answers such a timestamp as not known and misses a real difference (2026-12-14T10:00Z against 2026-12-14T11:00:00Z answers false). Acceptance: OTHER-VALUE? compares a V4 timestamp without seconds by its instant, through a reader DATE or ODATA already owns, with no copy of one; odata-test pins that pair as other and 10:00Z against 10:00:00Z as one; the contract paragraph in src/lib/odata.f drops its 'without seconds is not known' clause. Depends: none. Claim: unassigned.
