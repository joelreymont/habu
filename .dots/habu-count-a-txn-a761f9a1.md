---
title: "Count a transaction's written pages as checked at its commit"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T22:03:29.413834+01:00"
---

Problem: a page this process wrote and committed is read and checksummed sealed on its first read after the commit (READ-SEALED from READ-PAGE or BODY-PAGE in src/lib/db.f), though the writer knows its kind and bytes: 25,568 of 714,480 sealed reads in a Zen start (carl-own9, /tmp/carl-own9/logs), 151 + 277 after a 1,904-fact import's commit (carl-imp). Marking at first read and marking at commit are equally safe: neither checks a marked page again. Acceptance: after a commit, the pages it wrote carry their kinds in the shared map, so no handle of the process reads them sealed; lean-habu's render and proofs for the generated words that change; a db test shows a committed page read with no sealed read; the Zen start count drops by those reads. Depends: none. Claim: unassigned.
