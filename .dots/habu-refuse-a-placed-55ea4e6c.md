---
title: "Refuse a placed file's bad destination before -o"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T04:56:14.825937+01:00"
---

Problem (review of zssmmpuz, 2026-12-20, pre-existing): hb-build places each $ORIGIN library, bundle entry and licence text beside -o after -o is written, so a directory (or other non-file, non-link) at a destination fails the build after -o changed (run T: <out>/LICENSES/t1 a directory gave exit 74 'cannot replace output' with -o written and the record already claiming t1). Also HBB-RECLAIM-OUT (tools/hb-build-lib.f, ~:355) sweeps .habu-stage-* directories only in -o's directory, so a killed text or record write leaves its stage directory inside LICENSES/. Acceptance: before -o changes, a destination that exists and is neither a regular file nor a link is refused (DATAERR, naming the path); stage directories a killed placement left in LICENSES/ are reclaimed as -o's are; a warm-engine test of each, failing on today's code. Depends: zssmmpuz landed. Claim: agent=stuart.
