---
title: End a TCP4 send slice with a send
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:21:10.929402+01:00"
---

Problem: src/lib/net/tcp4.f AFTER-ROOM's idle arm (:435-441, ROOM-BY :425-432) answers empty when poll(POLLOUT) times out without sending again; a Linux unix stream socket polls ready only once three quarters of its send buffer is free, while a send succeeds once one queued frame is taken, so empty does not mean the peer took nothing and DB's PUT-OUT cuts a halted task's frame on a slow but live server (tim's feature review, F1, demonstrated on spark: spark:/home/joel/Work/maki/.jj-ws.noindex/tim/.out/lane/rvhaltreq-report.md). Acceptance: a slice always ends with a send; a peer that frees one frame during the wait sees moved, one that takes nothing still sees empty, with tests. Depends: none. Claim: jerry, lane jb-sendslice.
