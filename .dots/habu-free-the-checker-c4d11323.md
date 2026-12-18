---
title: "Keep the checker's tables to one file's working set"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T09:32:30.821534+01:00"
---

Problem: the checker keeps every word's compile data (effect graph, symbol, hash indexes, record memo: about 480 B per symbol) for the whole process. Measured with installed hb bc9444df: Tender's secrets-start-test load holds 31.6 MB of checker tables in 234 tables for about 56,000 symbols; a program of `: MAIN ( -- ) ;` (795 symbols) holds 1,792 kB in 73 tables, most of them a page each for a few entries. Joel, 2026-12-18: "checker tables should use <1mb per process, prove me wrong!", "our memory use should be minimal with 560 symbols", "shrink this to a bare minimum required!". Acceptance: a published word's only permanent checker data is its type text at its record, rendered in every load; the word-level stores hold one loaded file's working set and are cut when that file ends; a small program's checker tables stay under 1 MB; Tender's load holds its type tables plus its largest working set, with the load time measured before and after; Tender's and Zen's suites load and pass. Depends: none. Claim: agent=carl workspaces=.jj-ws.noindex/carl-ckm (measurement), .jj-ws.noindex/carl-cks (small tables).
