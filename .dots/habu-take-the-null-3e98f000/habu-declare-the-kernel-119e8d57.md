---
title: "Declare the kernel's table bases and optional cells privately"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:35:56.735441+01:00"
---

Problem: files before src/core/layout-buffer.f (boot :98) declare pointer cells only through the public TRUSTED: PTR- definers (src/core/pointer-storage.f:42-77), which Joel ruled deleted (2026-12-08). Acceptance: four private definers in package POINTER-STORAGE, scratch and persisted each: a growable table's base (read unchecked within its capacity, unreachable at capacity 0) and an optional cell answering ^nullable<a>; declared by a checked clause and a private CAST:, no TRUSTED:; the chain check. Depends: Make nullable a built-in family.
