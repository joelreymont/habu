---
title: "Order the engine's hot words together"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T08:02:22.927130+01:00"
---

Problem: the engine lays words back to back in load order at 4-byte steps with no alignment or hot/cold order, so on neubau's Zen load 90% of executed instructions sit in about 2340 64-byte lines of a 3072-line L1I (192 KiB, 6 ways, sets every 32 KiB), and where code lands sets how exposed a build is to set conflicts: placement-only pads moved L1I misses from 7.12M to 7.97M and cycles by up to 31M on one copy (/tmp/jb-place on spark: mapshift.txt, smp/, l1i.txt). Acceptance: a design, from the code and a profile of the Zen load, of how a build orders or aligns hot words (what input it reads, how warm = cold and stage 3 = stage 4 hold), with its effect measured over fresh copies (docs/debugging.md Timing a change) in a throwaway build; then its lane, or the reason none is worth it. Depends: none.
