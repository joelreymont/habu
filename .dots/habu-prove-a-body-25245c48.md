---
title: Prove a body immediate defines no word
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T13:22:17.816299+01:00"
---

Problem: docs/design.md:350-353 says an immediate in a checked body defines no word and adds nothing to the definition, so the body the check sees is the body compiled; but IMM-READS (src/core/checker.f near :31769-31778) admits a CTL-OPAQUE body immediate whose body was deferred, so nothing proves it defines no word: such an immediate could change the dictionary in the middle of a body, and the interpreter (which acted on what it found when it read each token) and the checker (which looks again at ;) would then see different words. Found by the design of habu-look-a-token-73276aaa. Acceptance: a body immediate the checker cannot prove defines no word is rejected (or its effect is proven), with a test; whether any of the 9351 programs or Zen's or Tender's code has one is reported first, since a new rejection needs Tender's and Zen's suites before an install. Depends: none.
