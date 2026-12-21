---
title: "Decide whether a NEWTYPE's casts are its package's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:06:41.205282+01:00"
---

Problem: docs/forth.md:900-903 admits a CAST: into another package's cell family as the writer's claim, so a NEWTYPE whose casts are private is not opaque: in carl's reproducer /tmp/carl-newtype-probe (cast.f, castin.f) package PB writes CAST: OUT ( PA:lent -- n ) and CAST: VIEW ( ^n -- ^PA:lent ) and both load. Zen's dot zen-free-the-terms-15fd57a1 relies on them being rejected. Rejecting them removes a documented capability, which needs Joel's consent. Acceptance: a census of foreign casts into or out of a family in Habu and its consumers, then Joel's ruling; if rejected, a CAST: naming a family declared in another package is rejected with a test, every use moved first. Depends: none. Claim: jerry, census lane jb-castcensus.
