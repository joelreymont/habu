---
title: Retarget only the pending record in the kernels
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T12:27:37.234417+01:00"
---

Problem: xref-retarget (BXREFRETARGET src/habu/habu1.f near :2887 and its x86-64 twin in src/habu/kernel-x64.f) takes a record index and can rewrite a live record's entry cell; since PUBLISH-REC (src/compiler/native/publish.f) passes ndict@ itself, that live branch is unreachable, and the rule that a live record's entry never changes (which the xt index in XREF:ENTRY-REC relies on) is held only by that one call site. Acceptance: xref-retarget retargets only the pending record (index argument dropped), on both kernels together, so the rule is the primitive's; the kernel change is installed staged as the bootstrap requires; every test that retargets a live record (test/x86-64-kernel-atomics.f near :206) is updated to the pending record; the nine suites pass. Depends: none.
