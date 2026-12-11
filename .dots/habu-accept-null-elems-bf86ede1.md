---
title: Accept null elements in OData complex collections
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:00:29.331665+01:00"
---

Problem: OData JSON 4.01 section 7.4 allows a null element in a collection of a complex type unless Nullable is false, but ODATA:WIRE-ENTITY rejects one ({"Branches":[null]}, as odata.f's package comment declares) and COPY-ENTITY rejects one too (response.f SCALAR's record arm), so both must change together or the round trip breaks (review of 2bbc6f9c, L13; a separate item slot for complex-collection elements, nullable-aware, worked in scratch). Acceptance: both accept a null element where Nullable is not false and reject it where it is false; odata.f's comment says so; odata-test covers both directions. Depends: none. Claim: unassigned.
