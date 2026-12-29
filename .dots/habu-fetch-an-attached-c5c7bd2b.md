---
title: "Fetch an attached store's pages many at a time"
status: active
priority: 2
issue-type: task
created-at: "2026-12-27T20:08:40.035053+02:00"
---

Problem: a client attached to a served store fetches each missing page alone, 4 KiB per round trip (src/lib/db.f FETCH), so at 1 ms (Maki on prod1, its Zen on zen1) it reads at most 4 MB/s: Maki's first edit of a design with 2,100 parts makes 3,485 fetches one after another, 4.1 s; its start 303, 0.4 s. Replayed from traces, blocks of 64 KiB make 3,455 into 272 and 295 into 59; rows read by hash are scattered, so a caller that knows its keys should ask for all of them at once, a few trips per tree level. Measured on weltbau 2026-12-27 (/home/joel/Work/maki/.jj-ws.noindex/tim/.out/van/storenet/report.md). Acceptance: both, with the trips of those operations counted before and after at 1 ms, and no slower on a unix socket. Depends: none. Claim: agent=tim workspace=.jj-ws.noindex/tim-fetchblock.
