---
title: Keep a made word as generic as its clause
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:05:07.471351+01:00"
---

Problem: `: DF ( -- ) create 0 , does> ( a -- a ) drop ;  DF F  : U ( a -- ) F drop ;` is E-NONPARAMETRIC-EFFECT (restricted by raw storage) at U, where a colon word with the clause's signature and body loads (/tmp/jerry-mkq3/p2/rq1-rq4.f, rq4c the colon twin): the made word's record raises every variable but a scope's or region's to RAW, as SIG-RAW-SEAL does for a body no walk saw, though the clause's body was walked. Acceptance: a made word answers every caller as the colon twin does, by load and check; a clause that stores through its data field keeps the marks that walk found. Depends: habu-tell-a-made-672a69f2. Claim: unassigned.
