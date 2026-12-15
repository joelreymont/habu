---
title: Refuse an OData string longer than its MaxLength
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:41:09.992408+01:00"
---

Problem: ODATA's metadata reader keeps no MaxLength on a property (src/lib/odata/metadata.f near :229), so ODATA:KEY's string branch (src/lib/odata/key.f near :295, QUOTED near :161) and WIRE-ENTITY (src/lib/odata/response.f near :1913) pass a value longer than the property allows; SAP then answers 400 Malformed URI literal syntax or Property has invalid value instead of the caller refusing it (EquipmentPartnerType EquipmentPartnerObjectNmbr Edm.String MaxLength=6 with 1000000; mark, spark:/tmp/mark-habu-maxlen/maxlen.md; fixture /home/joel/Work/SAP/test/fixtures/equipment-metadata.xml). Acceptance: the reader keeps MaxLength of a V2 and a V4 string property (absent or max means none); KEY and WIRE-ENTITY refuse a string value longer than it, counted in characters (code points), with an error that names the property and its MaxLength, in the form the type errors already take; tests in the odata suite for a key and a body, failing on master; the odata suite and file-objects pass. Depends: none.
