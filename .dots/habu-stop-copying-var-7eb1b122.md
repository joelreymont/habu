---
title: Stop copying variable-free param terms at each call
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:46:03.253430+01:00"
---

Problem: EFF-APPLY's instantiations copy 168067 outermost param terms that hold no variable on the Zen load, 74.0M instructions (about 86.8M with E-INST-FROM's per-call cost) of the 310.7M instantiation spends; 158354 of them are a single param node with no args, and all come from 1102 distinct stored nodes (/tmp/jb-paramground, master e62ba273). Acceptance: a design, from the code, that makes such a term cost no copy per call, exact under trials (TRIAL-REST), USIGS moves and truncation and every per-param table (PARAMHID, PARAMFV, the generation-stamped caches), with its expected saving; then its lane; the 9351 programs identical; the Zen load's instructions lower and cycles not higher. Depends: none.
