---
title: "End a compile's statement bytes once written"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T19:53:07.668849+01:00"
---

Problem: at a compile's peak most of the syntax arena is dead: on emit-test's opt-nested-spread k=48 (wide store), when EMIT-PLAN (src/lib/sparql/emit.f ~:679-681) maps its last 64 KiB chunk for the parameter map after the second WRITE-REL, 370,316 of ~376,000 live bytes are never read again; so is a CTE the statement lists but never reads (emit-walk.f ~:1429, UNREAD-CTES emit.f ~:669; exe1-report.txt case b). The design: the statement written once its parameters are sent, so nothing maps after the write; the statement's text, the top-level records, the unread CTE's body and the per-node tables are given back at COMPILE-IN's cut, and a nested group's region blocks at END-REGION onto the plan's spare list, which a request that looks there reuses. Its second part, OPTIONAL-ITEM's copy-out scratch drawn from a region of its own (emit-item.f ~:1235-1243, "C1"), raises peaks: the region's blocks go back to the plan's spare list and are taken for lasting text, so each level maps new syntax-arena chunks (k=48 stays at 458,752; 9 accepted cases' peaks rose; exists-optional-filters' maximum fell from 70 to 66); and k=48's sixth syntax-arena chunk maps after the copy-out even with no work-arena map. Acceptance: each of those bytes is given back by the point after its last read that the design names: unmapped, or returned where the compile's later requests take from (a block spare on the plan's list counts); statements identical; no peak up, and opt-nested-spread k=48's peak at or below master 5cb63f6d^'s 425984; no accepted maximum down. Depends: none.
