---
title: "Read a transaction's own body pages through the map"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:41:14.235569+01:00"
---

Problem: BODY-PAGE (src/lib/db.f) reads a body page past COMMITTED-END, one the open transaction wrote itself, through READ-SEALED (pread and checksum) every time: BODY-IN holds one page and pages past COMMITTED-END are never marked. Zen's start trim (Zen 31da9ff2 on Habu ywzzvlpkntsw) made 273,385 such reads, 250,582 of them again inside its one transaction. A page the process wrote needs no check: its bytes are the ones it wrote, the same trust a marked page gets once checked. Acceptance: a db test shows a transaction that writes body pages and reads each back twice makes no sealed read of them; Zen's start trim makes no BODY-PAGE read past COMMITTED-END. Depends: Habu 'Share one page map per pages file' (ywzzvlpkntsw) landing. Claim: unassigned.
