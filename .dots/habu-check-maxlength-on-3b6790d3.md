---
title: Check MaxLength on OData parameters and type definitions
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:55:01.744502+01:00"
---

Problem: since the MaxLength check on keys and bodies (habu-refuse-an-odata-b0bedaf0), a V4 TypeDefinition's MaxLength is not read, so a property typed by one has no limit, and function and action parameters' MaxLength is not read, so CALL-ARGS and CALL-BODY (src/lib/odata/response.f) send an over-long string that SAP then answers with a 400 instead of the caller refusing it (found by the MaxLength lane, /tmp/jb-odmax). Acceptance: MaxLength read on a V4 TypeDefinition (a property typed by it takes its limit) and on V2 and V4 operation parameters; CALL-ARGS and CALL-BODY refuse a longer string as KEY and WIRE-ENTITY do, naming the parameter and its limit; tests in the odata suite failing on master; the odata suite and file-objects pass. Depends: habu-refuse-an-odata-b0bedaf0.
