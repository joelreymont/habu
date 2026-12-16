---
title: "Read a family's linear flag without its lookup chain"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:54:47.708058+01:00"
---

Problem: after LIN-FREE? (change kmuvxpxu) a param's linear count costs 261 instructions, about 120 of them reaching the family's stored linear flag through the TFAM-CON-LIN-XT defer, the C2 family checks, TFM-FLAG@, TFM@, TFM-AT and TFM-ENSURE (src/core/checker.f, type-family.f); the flag changes with TFM-EPOCH, so a mark set at the family's making cannot hold it. Acceptance: the flag reads in a few instructions while TFM-EPOCH stands (a memo per family stamped with the epoch, or the flag kept where the param is), exact; the 9351 programs identical; the Zen load's instructions lower. Depends: habu-fuse-the-linear-5df02a53.
