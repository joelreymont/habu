---
title: "Lay hot words out so the Zen load's code cache stays stable"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T04:27:13.826957+01:00"
---

Problem: the Zen load's L1I refills move by up to 4.6% (15.6M) when a dead word shifts later code, with no code changed (/tmp/jb-l1i: pad engines p q r s t u), so a compiler change's cycles depend on where words happen to land as much as on the code it emits (fewer-frames lane 1 measured +2.7% refills in one layout and -1.2% in another). Acceptance: a settled design for placing hot words (for example an order taken from a profile of the self-build and the Zen load), its cost, and a measurement showing the refill spread between layouts shrinks and cycles fall; arm64 first. Depends: none.
