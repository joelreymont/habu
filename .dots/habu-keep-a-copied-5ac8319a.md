---
title: "Keep a copied tree's REVISION through install"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T11:30:12.425147+01:00"
---

Problem: tools/install.f BUILD (:225-234) copies src, tools, test and bin, and RECORD (:216-223) writes REVISION only from jj. Installing from a copy of an installed tree (neubau: no jj workspace) drops the REVISION the copy holds, so the installed tree differs from the one it copies and names no commit. Acceptance: installing from a root that is no jj workspace and holds REVISION gives a tree whose REVISION equals the root's; a jj workspace still records jj's id; a root with neither still says why. Depends: none. Claim: unassigned.
