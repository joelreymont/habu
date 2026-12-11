---
title: Check whether a return-stack output can hold a quotation block
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:14:39.494508+01:00"
---

Problem: LINK-HAND, OUT-LINK-RET? and SELF-LINK-SETTLE (src/core/checker.f) each ask SGROUT @ b ROW-HOLDS-BLOCK? under SGHASR, but docs/forth-card.md:272 admits only | U -- U on a signature's return stack, so the arm may never hold a block; no probe has reached it. Acceptance: a probe reaches the arm and a test holds it, or the three arms are deleted with the evidence that none is reachable. Depends: none. Claim: unassigned.
