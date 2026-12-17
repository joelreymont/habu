---
title: "Make no frame for a local store the close cuts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T11:28:15.199958+01:00"
---

Problem: a local bound at entry (`{: r:n :}`) that crosses no call takes no home, so BIND-CELLS's SLOT-PUT runs EMIT-SLOT-STORE (src/habu/t0-emit.f near :507), whose eager `true EMIT-FRAME` makes the frame at entry; at CLOSE, CUT-UNREAD (src/habu/t0-place.f near :217) cuts that store because no load reads the slot (the value stays cached), but the prologue it made stays: UNSTALED-LAYOUT? makes its frame on all 1,982,680 entries though 343,788 reach its call (4.92M instructions on the Zen load), and the same holds for any word with that shape, replay or not (reproducer /tmp/jb-rpframe/repro.txt). Separately USE? (src/habu/t0.f near :3733) counts a replay whose binds PLACE-REPLAYED all drops as a frame use. Acceptance: first the exact count, on the Zen load, of frames made only by a slot store that CLOSE later cuts (entries of such units, instructions spent), then the change at the cause (for example a store on a frameless path kept pending in its register and flushed when the frame is made or the register is written; the design chosen from the count), arm64 first with x86-64 and Wasm byte-identical; USE? counts a replay as a frame use only when a bind is placed; the 9351 programs identical; the Zen load's instructions lower and cycles not higher. Depends: none.
