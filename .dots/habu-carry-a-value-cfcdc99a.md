---
title: Carry a value record into warm builds
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T22:24:43.666000+01:00"
---

Problem: a VALUE-RECORD declared in a part the linker caches gets no type entry (TYPE-ENTRIES in src/habu/linker.f writes entries for families and linear types only, and nothing replays the declaration), so a warm build that recompiles a later part naming the record rejects it E-UNKNOWN-SIGNATURE-TYPE where the cold build accepts. Reproducer, built with tools/hb-build.f: w.f declares `VALUE-RECORD rqvr x n END-VALUE-RECORD`; p.f requires w.f and names rqvr in a stack effect; main.f requires p.f. The cold build passes; after a word is added to p.f the warm build rejects at p.f's rqvr, and a cold build of that source passes. Acceptance: that warm build succeeds and its target equals the cold build's. Depends: none.
