---
title: "Leave no name when a definer's cell cannot be stored"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T08:26:25.299030+01:00"
---

Problem: a marking definer (src/core/pointer-storage.f:66-67 `create here 0 , ptr-cell-mark does>`, and prims.f:194 and 261, generated-declaration.f:236, fork-child.f:32, task.f:1556 and 1600, layout-buffer.f:304, ffi-abi.f:239-258) marks its address cell after `create` has published the declaration (DEF-CREATE src/habu/interpreter.f:2519-2521 > DEF-ADDR-PUBLISH :2481-2488 > TRUST-RAW src/core/checker.f:26563-26574). When the table's grow fails (the kernels' (MARK), src/habu/habu2.f:1701-1745 and kernel-x64.f MARK-GROW, -9855 E-XTCELL-GROW) the name is left as a plain created word with `-- ^a` over raw storage, its does> clause never run. No operation reserves table room without adding an entry (src/habu/address-cells.f). Acceptance: a declaration whose cell cannot be stored leaves no name and no checker record of it; test/address-cell-storage-oom (which now covers only the table's failed grow) gains the definer's case. Depends: none. Claim: unassigned.
