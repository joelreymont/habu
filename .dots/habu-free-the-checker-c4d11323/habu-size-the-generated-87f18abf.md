---
title: "Size the generated-name index's slots by its entries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:29:16.906751+01:00"
---

Problem: TFAM:GNX-GROW (src/core/type-family.f near :1573) doubles the entry capacity and sizes the slot table at twice that capacity, not twice the entries: 432 kB resident on Tender's load (524 kB asked, /tmp/carl-ctab/tender.report at ff11d121), the largest permanent table the symbol-cut feature added (feature review 2026-12-18). Acceptance: the slots sized from GNX-N (a load factor at most a half, rebuilt as GNX-BUILD already rebuilds), answers unchanged (the suite; Tender's and Zen's loads' output); the GNX rows on both loads before and after. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-mem-gnx.
