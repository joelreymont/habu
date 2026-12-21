---
title: "Derive a store handle's map once per page visit"
status: active
priority: 2
issue-type: task
created-at: "2026-12-21T07:33:44.417852+01:00"
---

Problem: DB:KIND-AT (src/lib/db.f:648-655) runs 58 instructions once per page visited (about 11% of Zen find's instructions, 2.4M calls per find query); about 20 of them re-derive the active handle four times (COMMITTED-END @, EXTENT?, EXTENT @ twice, each inlining ACTIVE through 13 SCRATCH), and EXTENT and EXTENT-FROM are loaded twice; MAPPED (:658), called right after TREE?/BODY? in POINT-PAGE and BODY-PAGE, derives ACTIVE, EXTENT and EXTENT-BASE again. The store's words run 405-512 instructions per page visit in every Zen query shape. Root cause and samples: /tmp/carl-kindat (kindat.dis, kindat.samples) on spark. Acceptance: a page visit derives the handle's map once; instructions per Zen find call before and after; db tests pass. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-kindfix.
