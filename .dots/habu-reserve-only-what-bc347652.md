---
title: Reserve only what a DECIMAL difference can need
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T08:07:29.046429+01:00"
---

Problem: src/lib/decimal.f SUM reserves max+1 limbs before it adds or subtracts, but a difference of equal-signed magnitudes never grows past max limbs; with an allocator that cannot grow, the extra limb can reject E-MEM-SIZE where the difference fits (lane jb-decadd's finding, 2026-12-21). Acceptance: SUM reserves max+1 limbs only where the signs make it a sum, and a test with a capped allocator shows a difference at exactly max limbs succeeds. Depends: none. Claim: unassigned.
