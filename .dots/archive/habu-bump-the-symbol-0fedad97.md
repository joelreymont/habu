---
title: Bump the symbol epoch when the primitive table resets
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:21.499135+01:00"
closed-at: "2027-01-02T10:51:44.542911+01:00"
---

Problem: src/core/checker.f PTABLE-START resets #PE without bumping HIDX-EPOCH; the PRM memo is right only because no primitive lookup runs before it. Acceptance: a primitive memo can never answer from a table PTABLE-START reset. Depends: none. Claim: unassigned.
