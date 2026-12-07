---
title: "Learn a part's stores without copying data"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.412353+01:00"
---

Problem: per compiled part, src/habu/linker.f still does work that grows with what lies below the part: COPY-BELOW copies, and DIFF-RECS! compares, every earlier record; RESET-SCRATCH walks every address-cell entry once per piece, and ENTRY-OF once per changed cell; each kernel ask (PAGEMAP_SCAN, two per part) walks the page tables of the whole space below. Earlier data is already copied and compared only on the pages written since the part started (kernel write tracking, Linux 6.7 and later); macOS is dot habu-find-stores-on-f7318091. Acceptance: a part's checks cost what the part changed, not what lies below it, still finding every store FIND-STORES finds today; cold Maki and engine builds timed before (master 674199ee) and after the kernel write tracking; warm equal to cold. Depends: none. Claim: unassigned.
