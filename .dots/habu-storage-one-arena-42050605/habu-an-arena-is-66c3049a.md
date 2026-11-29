---
title: An arena is one reserved range with a bump pointer
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T19:47:42.321667+01:00"
---

Problem: src/lib/arena.f maps chunks (a 16 KiB first chunk, each later one the last plus a quarter) and links child arenas into their parent, so ARENA:PEAK follows chunk boundaries rather than held bytes: cutting held bytes raised a SPARQL compile's peak from 770,048 to 819,200 B, and up to 268 KB of the newest chunk sat unused at SPARQL peaks. Settled (parent, point 1): one reserved range with a bump pointer, no chunks, no arena-inside-a-parent mechanism; a child arena keeps only its meaning, released with its parent. Acceptance: arena.f maps no chunks; ARENA:PEAK is what the range made usable; every SPARQL compile of a query of up to 16,384 characters stays within 1 MiB on the emit-test descriptions; Habu, Zen, Maki and Tender build cold and warm equal. Design first; the reserved size's public name is Joel's. Depends: none. Claim: unassigned.
