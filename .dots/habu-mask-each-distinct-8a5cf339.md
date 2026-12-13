---
title: Mask each distinct call edge once per walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T03:59:33.656645+01:00"
---

Problem: CALL-EDGE-MASK (src/core/checker.f:11360) is 1.50/2.23/2.77% of the loads' instructions: 35% of its calls repeat an edge already in the walk's list, almost all return-stack edges CALL-THROW-KEPT (:25150) pushes on every throwing call, most matching the very next edge (the list's mask is an AND, so a duplicate changes nothing); and XMASK-OF (:10749) rebuilds the base row's offset table for every edge though each walk has two bases. The XEDGES-MASK memo hits 91/59/110 times against 23,667/29,795/53,691 misses. Measured on Zen, tender, tenderd loads, master 24517f8c (/tmp/jb-real4/out, /tmp/jb-real4/gdb). Acceptance: an edge equal to the list's head is not pushed (XEDGE-PUSH near :10602); each base's offset table built once per walk while nothing binds (its life stated); the memo deleted if it still pays nothing; instructions fall accordingly; every verdict and message unchanged on the 9351 checker programs; the nine suites pass. Depends: none.
