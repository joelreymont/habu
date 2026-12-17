---
title: Predict calls from copy words in tier 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T23:58:03.040386+01:00"
---

Problem: tier 0's CALLS? (src/habu/t0.f) answers false for a copy word that still compiles to a call or whose replay stores a local in the frame, so LEAF-CLOSER and home placement (CROSSING) misjudge such words (speed only); shrink-wrapping (change ynvxuzmn) had to add COPY-USES to count them as frame uses. Since kept data addresses (7f12f45c, 55fc7b4d, b73a825a), a copy word whose last step compares with no if/while/until after it is called (REPLAYED? false) yet CALLS? counts it as no call, so loops such as AT-OFF, HOLDERS and REBASE count as leaf loops and rebuild their entry-built addresses at every back edge (+4 instructions an iteration in AT-OFF; 12 engine words larger). Acceptance: one predicate answers whether a token becomes a call or uses the frame, copy words included, used by CALLS?, LEAF-CLOSER, home placement and the frame's uses; the 9351 programs identical; the Zen load's instructions not higher. Depends: habu-make-a-frame-5f30d6bf.
