---
title: "Snapshot a profile's peak where memory grows without events"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T09:38:17.792848+01:00"
---

Problem: the memory profiler takes a snapshot when live asked bytes pass 9/8 of the last snapshot's (src/habu/memory-profiler.f:964 DUE?), and at exit. Asked bytes count NORESERVE reservations whole (LINKER:RENEW asks 273 GB) and miss growth inside them, which makes no event, so after the first reservation no snapshot fires. Tender's CLI build under --memory-profile on neubau (installed hb 3dc24169) reports a peak snapshot of 61728 kB resident against VmHWM 139680 kB (/tmp/carl-hbmem/mp-cli.txt on spark): the 78 MB the build held at its peak is in no profile. Acceptance: that build's peak snapshot holds at least 8/9 of its VmHWM, and its containers name what the 78 MB is. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-mpk.
