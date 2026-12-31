---
title: Read OData documents and answers in pieces
status: active
priority: 2
issue-type: task
created-at: "2026-12-31T22:12:28.910569+01:00"
---

Problem: ODATA:METADATA (src/lib/odata/metadata.f) takes a service's whole $metadata text and ODATA:PAGE (src/lib/odata/response.f) a page's whole JSON value, so sapd holds each SAP answer whole, 5.5 MB for its largest description, though XML:INIT-INPUT and JSON:FEED read in pieces. METADATA keeps the text only to compare a repeated declaration's bytes with the first's and to place a rejection (DOC-SOURCE, :706, :1375). Acceptance: a program gives a $metadata document and a page of records through a fill, as XML:INIT-INPUT takes one, and gets the same model, and each record alone with the page's count and next link; memory follows the model and the longest record, not the text; METADATA, PAGE and their callers stay as they are; both ways are shown equal on odata-test's documents and drawn cuts. Depends: none. Claim: agent=mark workspace=.jj-ws.noindex/mark-odata.
