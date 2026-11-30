---
title: "Test the Azure store's reply edges"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T14:38:21.525394+01:00"
---

Problem: src/lib/secret/azure-test.f covers escapes, 404, 403, 503, the metadata 400 and 410, identifiers, read-only and the bind checks, but no case shows: a 200 whose value is not a string or that has no value (src/lib/secret/azure.f value read); an answer past AZURE-ANSWER-CAP (:44, :178) refused rather than read in part; a lost transfer (:90 CURL:LOST?) read as E-UNAVAILABLE; a lone surrogate, an empty value, a NUL value and a value over 4 KiB. Tender's review of its move onto this store (2026-11-30) found the gaps after Tender's own cases for them went with its store. Acceptance: each edge has a case in azure-test.f that fails when the store's handling of it is removed. Depends: none. Claim: unassigned.
