---
title: "An EXPORT alias keeps its source's kind"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T01:47:56.107196+01:00"
---

Problem: an EXPORT alias copies its source's code entry, length and flags but keeps its kind only when it is VAL (arm64 ALIAS-RECORD src/habu/habu2.f :974, x86-64 ALIAS-RECORD-BODY src/habu/kernel-x64.f :3696), so tier 0 compiles a mention of an aliased variable or cast as a call of its body: 8,147,355 such calls on the Zen load (master 77dfc587+), 0.35% of its instructions; a fix copying the whole kind measured -47.85M instructions with the 9351 programs identical (change nrwkpuwo, not landed: habu1.f and habu2.f are machinery being replaced, docs/design.md). Acceptance: the one interpreter's alias keeps its source's kind and tier 0 compiles an aliased variable inline; test/export-package.f's XPK-VC:VARIABLE-ALIAS case (in nrwkpuwo) passes. Depends: none.
