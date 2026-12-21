---
title: Judge 0= and 0<> on a NEWTYPE by one rule
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:06:41.216417+01:00"
---

Problem: in /tmp/carl-newtype-probe, 0= on a PA:lent (zero.f) loads while 0<> (z2.f) is E-MISMATCH, though both test a cell against zero. Acceptance: the checker types 0= and 0<> on a family value by one rule, stated in docs/forth.md beside NEWTYPE's = and <>, with a test of each. Depends: none. Claim: jerry, census lane jb-castcensus.
