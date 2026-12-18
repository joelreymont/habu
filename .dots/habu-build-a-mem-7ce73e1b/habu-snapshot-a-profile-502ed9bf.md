---
title: "Name the heap blocks in a profile's peak snapshot"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-18T09:38:17.792848+01:00"
closed-at: "2026-12-18T11:32:25.385400+01:00"
close-reason: "Tender CLI build, warm, on neubau: peak snapshot 133056 kB of VmHWM 141936 kB (93.7%); anonymous memory no recorded call 2676 kB, was 8864 kB; [heap] no live block holds 127 kB, was 1136 kB; LINKER:READ-KEEPING's block is a node of 5916 kB"
---

Problem: Tender's CLI build under --memory-profile on neubau: with snapshots taken when resident pages pass 9/8 of the last snapshot's (src/habu/memory-profiler.f DUE?), the peak snapshot holds 132976 kB against VmHWM 144624 kB (/tmp/carl-mpf/mp-cli.txt on neubau), but its containers miss the heap blocks: ANON (src/habu/memory-profiler.f:786-790) gives an anonymous mapping's pages only to recorded spans, the profile's own and the shared, and a heap block is no span, so libc's mapped heap chunks fall to K-ANON. LINKER:READ-KEEPING's 6058002-byte block, live from event 702 to event 4077, is inside the event-4004 snapshot's "anonymous, no recorded call" 8864 kB. Acceptance: that build's peak snapshot holds at least 8/9 of its VmHWM, and its containers name what the 78 MB between installed hb 3dc24169's peak snapshot (61728 kB) and its VmHWM (139680 kB, /tmp/carl-hbmem/mp-cli.txt on spark) is. Depends: none. Claim: unassigned.
