---
title: "Give a build's wordlist ids back at its close"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T03:06:34.155102+02:00"
closed-at: "2026-12-07T02:34:22.933885+01:00"
---

Problem: every LINKER:WITH build takes wordlist ids its close never gives back: MOVE-IN mints three before SAVE records anything (src/habu/linker.f MOVE-IN), the build's files and packages mint more (FILE-WID), and the close's `moved` step (UNDO, RESTORE, FORGET-SPACE) drops their records but leaves WIDN-CELL (src/habu/layout.f:155) counting up. Measured 2026-11-06: one startup-list build took 227 ids. A long-lived hb that builds again and again (agent iteration) runs the count up, and the sealed policy covers only ids below POLICY-WID-MAX (layout.f:886, src/habu/interpreter.f:513). Acceptance: after a build's close the next `wordlist` hands out the id it would have had the build never run, and every table keyed by wordlist id is back too; test/linker.f checks WIDN before and after a build that makes packages. Depends: the close restoring the access policy band (a build's ALLOW-PACKAGE bits name the ids it minted). Claim: unassigned, owner jerry.
