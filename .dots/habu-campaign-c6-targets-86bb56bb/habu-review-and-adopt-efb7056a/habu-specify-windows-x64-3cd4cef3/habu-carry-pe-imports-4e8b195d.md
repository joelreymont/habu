---
title: Carry PE imports in the kernel object
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T14:27:02.877719+01:00"
closed-at: "2026-12-02T14:54:40.300195+01:00"
---

Problem: a windows-x86-64 program's code reads IAT slots numbered by the tree's pe.f (sys.f:41-46), but PE:BUILD (pe.f:201-209, from link-data.f EMIT-IMAGE) writes the building engine's own import list, so an engine whose list differs from the tree's builds a program that calls the wrong function, unrejected. Acceptance: the import table comes from the kernel object, as ELF's and Mach-O's do; a tree whose import rows are reordered builds a correct program with an engine built before the reorder. Depends: none.
