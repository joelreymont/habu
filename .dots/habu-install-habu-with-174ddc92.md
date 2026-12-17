---
title: "Install Habu with CLEAR's silence and detach fixes"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T15:52:07.174670+01:00"
---

Problem: the installed Habu (21dbd1c9) lacks CLEARANCE:E-SILENT, the starved-Chrome command limit and the end of a command whose session detaches, which Tender's held-challenge lane and the DRC clearance work call; and it cannot build master since the & mark (9c2e9dee, ca601cde). Acceptance: master 540788340f75 qualified (suite, convergence, Tender and Zen load) and installed byte-identical to its candidate. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/habu-inst4.
