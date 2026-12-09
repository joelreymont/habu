---
title: Read and write an OData V2 Edm.DateTime in public
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:56:16.102038+01:00"
---

Problem: sapd builds V2 create bodies with dates and reads them back as /Date(ms)/ text; only private ODATA words read it (src/lib/odata/response.f MS) and none writes it. Acceptance: public words read /Date(ms[+-mmmm])/ to UTC ms and write /Date(ms)/; odata-test.f holds a round trip. Depends: none. Claim: unassigned.
