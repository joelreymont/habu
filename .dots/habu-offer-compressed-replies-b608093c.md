---
title: Offer compressed replies on a CURL handle
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T16:53:39.681574+01:00"
---

Problem: mark's sapd pulls SAP OData at about 2.4 MB/s; SAP answers a 2,037,568 B page as 35,721 B of Brotli, and CURL never asks for a compressed reply. Decoding on every handle broke the paused-read memory bound (16.8 MB held per paused read). Acceptance: CURL:COMPRESSED! (name: Joel 2026-12-03) makes one handle offer every encoding its libcurl decodes, the body arriving decoded; other handles stay unencoded; the word's comment says libcurl holds the decoded rest of a read while a transfer is paused. Depends: none. Claim: unassigned.
