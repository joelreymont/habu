---
title: "Keep a compile's cycles from moving with unrelated code"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:23:07.780426+01:00"
---

Problem: on neubau's Apple cores the same compile runs 0.7-2.5% slower or faster when unrelated code before it moves, with instructions equal within 5k of 55M (reproducer: /tmp/carl-gur on spark, sweep.sh, evab.sh, prof1.f). The structure is the core's memory dependence predictor: indexed by code address, its collisions change as code moves; a load that follows a store to the same data-stack cell is mispredicted and the core rewinds. Rewinds and memory-order violations track the cycles (5.7-11 cycles per rewind); return, indirect, instruction-cache and fetch-redirect counts do not. A shift by any multiple of 128 bytes up to 4 KiB (+12288 bytes included) still moves the cycles, so no placement or alignment rule removes it: the cause is the store-then-reload of data-stack cells on hot paths, which passing top cells in registers across calls removes.

Acceptance: moving unrelated code changes a compile's cycles on neubau by no more than run-to-run noise; carl's sweep shows it. Depends: habu-make-a-tier-155a1275.
