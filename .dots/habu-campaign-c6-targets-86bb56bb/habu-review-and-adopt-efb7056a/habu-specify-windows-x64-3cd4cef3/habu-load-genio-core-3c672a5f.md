---
title: Load genio-core.f in a Windows program
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.614224+01:00"
closed-at: "2026-12-08T10:02:41.146084+01:00"
close-reason: done on master
---

Problem: a windows-x86-64 program that requires src/lib/genio-core.f is rejected E-SEALED-PACKAGE at genio-core.f:51 (EXPORT BOOT:data-base); the Windows ENGINE-LIB-FILES list (tools/hb-build-core.f:366-378) does not carry genio-core.f. Acceptance: a windows-x86-64 program requiring genio-core.f builds and runs TERMINAL-READY? on pulsar. Depends: none. Claim: unassigned.
