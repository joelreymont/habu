---
title: "Narrow the generated-name index's entries and slots"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-18T19:29:16.906751+01:00"
closed-at: "2026-12-18T19:49:56.954243+01:00"
---

Problem: TFAM's generated-name index (src/core/type-family.f, GNX) holds a name cell and a generated word per entry (16 B) and an 8 B slot per hash position, so Tender's load holds about 512 kB of GNX rows (524288 B asked, /tmp/carl-ctab/tender.report at ff11d121). The name cell repeats the record's own name cell, which GEN-CELL reaches from the generated word, and a slot holds an entry index that fits 32 bits. Acceptance: an entry holds only its generated word (16 -> 8 B) and a slot is 32 bits (8 -> 4 B), load factor still at most a half, so Tender's GNX rows are about 256 kB; answers unchanged (the suite; Tender's and Zen's loads' output byte-equal to the base engine's); the GNX rows on both loads before and after; stage 3 = stage 4; the Zen load's instruction count within noise. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-mem-gnx.
