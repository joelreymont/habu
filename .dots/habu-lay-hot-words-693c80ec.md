---
title: "Lay hot words out so the Zen load's code cache stays stable"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T04:27:13.826957+01:00"
---

Problem: the Zen load's L1I refills move by up to 4.6% (15.6M) when a dead word shifts later code, with no code changed (/tmp/jb-l1i: pad engines p q r s t u), so a compiler change's cycles depend on where words happen to land as much as on the code it emits (fewer-frames lane 1 measured +2.7% refills in one layout and -1.2% in another). Acceptance (design /tmp/jerry-bugs/layout-design-result.md; prototype measured 2026-12-19, /tmp/jerry-bugs/hotband): the engine link lays a dense band of hot words first, in definition order, then the rest as today (LAYOUT, PLACE-LAID in src/habu/link-band.f; LINK-STRIPPED and Wasm unchanged); the list is a tree file of PKG:NAME names taken from the engine map, made by a Habu tool from a profile of the Zen load together with one of a cold self-build (the self-build alone covers 90% of the Zen load's samples, the Zen load's list 97-99%); the Zen load's cycles lower than master's beyond the copy spread on every pad layout, good L1I TLB state (prototype: -1.4%), instructions within 300K; gen 2 = gen 3, warm = cold; docs/debugging.md 'Timing a change' says the bad state is the engine file cached in 4 KB folios (evicting cures it; seen intermediate states and copies turning bad mid-session). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-hotlink, .jj-ws.noindex/jb-hottool.
