---
title: Reject a broken region nesting when checked
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:05:33.775389+01:00"
---

Problem: with one bump stack per region stack (mtxouxru), a vector or texts made in an outer region that takes bytes or grows while a nested region that ends is open puts its bytes in that region, which END-REGION zeroes (src/lib/region.f); nothing checks the rule, and the change hit it twice (the leaves' texts, ADOPT-ALL in emit-fold.f). Acceptance: such a break in emit*.f is rejected when the code is checked, with no runtime check; a deliberately broken caller is rejected; statements and peaks unchanged. Depends: mtxouxru.
