---
title: "Check the served store's spec mutants with TLC"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T01:58:25.518794+01:00"
---

Problem (norbert, 2026-12-21, TLC review of spec/DbStoreLock.tla): the mutants in the README tables of spec/DbStoreLock.tla and spec/DbServe.tla are spec edits checked only by an explorer; spec/DbTurn shows the form TLC checks (a Mutant constant with a cfg per mutant). Acceptance: DbStoreLock and DbServe gain a Mutant constant gating each README mutant and a cfg per mutant, and a TLC run of each (through norbert) fails exactly the property its row names; the README tables cite the cfgs. Depends: DbStoreLock's landing (change vrvytwsoqvxt) and h8gc's CHalt (usqlkwny). Claim: tim.
