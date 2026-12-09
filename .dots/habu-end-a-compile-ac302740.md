---
title: "End a compile's statement bytes once written"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T19:53:07.668849+01:00"
---

Problem: at a compile's peak most of the syntax arena is dead: on emit-test's opt-nested-spread k=48 (wide store), when EMIT-PLAN (src/lib/sparql/emit.f ~:679-681) maps its last 64 KiB chunk for the parameter map after the second WRITE-REL, 370,316 of ~376,000 live bytes are never read again (207,792 last read by that WRITE-REL: GROUP's region blocks, COPY-OPEN text chunks, NEW-REL pieces; 132,900 last read inside STATEMENT; hunt /home/joel/carl-briefs/zen-load/bnhunt-report.txt). The settled rule is that no compile byte lasts to the peak once nothing reads it. Acceptance: each of those bytes is given back (unmapped, or reused before the top grows) by the point after its last read that the design names; statements identical; no peak up, and opt-nested-spread k=48's peak at or below master 5cb63f6d^'s 425984; no accepted maximum down. Depends: none. Claim: unassigned.
