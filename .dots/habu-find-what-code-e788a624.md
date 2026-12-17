---
title: Find what code placement costs the engine in cycles
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:24:47.347084+01:00"
---

Problem: the body-walk change ywrnpnmp (eeb8bf3c) cuts the Zen load by 56.5M instructions yet costs about 0.7% more cycles on neubau (3685M to 3722M, all 10 pairs): branch mispredicts are equal, L1I demand misses rise 7.12M to 8.81M and dispatch bubbles 639M to 669M, the extra misses sit in words it does not touch (E-INST-FROM, E-INST-RESET, TWIN-OF, E-BUILD-AS, TFAM words) while its own fall; a control shifting code by 4 bytes (TOKEN-LEN alone) left cycles equal (/tmp/jb-bodywalk-scr). Acceptance: shown with placement-only builds (padding that moves code and changes nothing it runs) whether an 8-byte shift at CHECK-SCAN-WALK alone reproduces the cycles and misses, which lines collide, and how often small shifts move cycles by more than the noise; then the change to how the engine places code that makes a word's cycles depend on its own code, or the reason none is needed. Depends: none.
