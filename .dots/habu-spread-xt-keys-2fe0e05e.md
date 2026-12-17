---
title: "Spread xt keys so ENTRY-PUT's probes do not follow code layout"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:35:48.425370+01:00"
---

Problem: XREF:ENTRY-PUT (src/core/checker.f near :21951) is a linear-probing table keyed by xt times HIDX-MIX at up to 3/4 load; an unrelated fold-in that moved code addresses raised its probe-loop iterations on the Zen load from 288269 to 322477 (+930K instructions with ndict@'s) for the same 107305 inserts, and a simulation over the image's records shifting xts by -64..64 bytes gives a 5% swing (/tmp/jb-uwhy, change ykwrkyln). Placement-only pads of 0 to 64 bytes after CHECK-SCAN-WALK move the Zen load's instructions between 12885.84M and 12886.74M, fixed per engine (/tmp/jb-place on spark). Acceptance: the table's probe count on the Zen load stays within noise across placement-only builds (dot habu-find-what-code-e788a624's padding builds) and is no higher than today's best; the 9351 programs identical. Depends: none.
