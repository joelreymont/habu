---
title: An arena chains heap chunks of up to 64 KiB
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T19:47:42.321667+01:00"
closed-at: "2026-11-30T10:59:11.419533+01:00"
---

Problem: src/lib/arena.f maps chunks that each grow by a quarter from 16 KiB, so ARENA:PEAK follows chunk boundaries rather than held bytes: up to 268 KB of the newest chunk sat unused at SPARQL peaks. One reserved range per arena was tried and dropped: any fixed reservation caps either how many arenas fit (16 GiB: about 15 on a 39-bit arm64 kernel, 8,000 on 48-bit) or how large one grows. Joel 2026-11-30 (interview), replacing the parent's point 1 range: "Chunks up to 64 KiB": an arena chains chunks of one 64 KiB engine page, and a larger request takes whole pages of its own, so neither the count nor the size of arenas is limited and the unused tail stays under 64 KiB. A child arena is its own chain, released with its parent. Acceptance: arena.f reserves no ranges, and RELEASE keeps at most 4 zeroed first chunks per process for later NEWs, outside PEAK; ARENA:PEAK is the most chunk bytes held, children included; a randomized model test checks every live block's bytes, zeroed new bytes, each action run once and PEAK; every SPARQL compile of a query of up to 16,384 characters stays within 1 MiB on the emit-test descriptions; Habu, Zen, Maki and Tender build cold and warm equal. Depends: none.
