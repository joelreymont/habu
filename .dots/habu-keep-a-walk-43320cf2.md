---
title: "Keep a walk's state when a walk runs inside it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T13:54:28.718464+01:00"
---

Problem: NO-SCOPE?* keeps its state in the globals SCOPE-STATE and QUOT-HIT and reads them again after its Q>DIN (src/core/checker.f, find by name), and KEEP-QUOTS* does the same with QUOT-STATE; an open inside such a walk can make a pair whose bind runs TV-JUDGE, which calls NO-SCOPE? and overwrites those globals, so the outer walk may finish under another walk's state and answer wrongly (found by the nested-walk hunt, /tmp/jbn; not reproduced). This happens when the opened copy has waiting twins whose pair binds a variable with a scope state. Acceptance: each walk's state lives where a nested walk cannot change it (an argument or a save and restore around the open, chosen by what keeps one walk), shown for NO-SCOPE?*, KEEP-QUOTS* and any other walk that keeps state in a global across an open; a program whose verdict changes is built if one exists, with a test that fails on master; every other verdict and message unchanged on the 9351 programs; the Zen load not above master; the nine suites pass. Depends: none.
