---
title: "C4: a build's declarations write the product's records"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T21:30:41.274095+02:00"
closed-at: "2026-12-08T10:02:40.867186+01:00"
close-reason: no one shown to meet it
---

Problem: inside a build, the product's declaration words run as product code; each must write the facts of the product's own records through CHECK:FACTS! (src/core/checker.f:12097), which holds them for the linker while a build's space is open, rather than into tables hb's checker never reads. TRUST (checker.f:19733) and INTRINSIC (:15671, through RECORD-CONTROL-AT! :15431) do, by HOLD-AMENDED (:12110) and src/core/check-hook.f AMENDED (:574). Still open: `names:` (src/core/operand-rows.f:26) is answered through TOP-BINDING (checker.f:20197), and STRUCTURE's family registers through SD-REGISTER (src/core/structure-decl.f:423), neither checked yet against this rule. The list of writers is to be restated from the tree. The product's created words keep record bytes 32-39 (their facts offset) at 0 until habu-c5-the-linker-01e00e9d, since nothing lays their created text before the linker's prelude; hb's per-build stores carry them.
Acceptance: every declaration writer finds its record through the dictionary and writes the product's record's facts with CHECK:FACTS!; the list of writers checked is in the commit.
Depends: none.
Claim: unassigned.
