---
title: "Make no frame for a local store the close cuts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T11:28:15.199958+01:00"
---

Problem: a local bound on a path that holds no frame made the frame at once (a slot store CLOSE later cuts, or a home bind), so a word whose fast path leaves by an exit guard paid an entry frame it never used (UNSTALED-LAYOUT?, ARENA-ENTRIES-ENSURE; reproducer /tmp/jb-rpframe/repro.txt). The change holding such cells in their vregs until a frame is made is built and reviewed as two commits, pqvowltnwzry (slot cells) and zvtwmnnwtlst (home cells, stacked on it), with the Zen load at 11,995.6M and 11,807.2M instructions against master's 12,031.7M. Acceptance: both land with the Zen load's cycles not higher than master's over fresh copies (docs/debugging.md "Timing a change"); then the frames the Zen load makes are counted by maker (a call, WRITES, the structure rule, a bind into a vreg holding another cell, a replayed `if` while a cell is held), and any maker worth a change gets its own dot. Depends: none.
