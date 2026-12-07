---
title: Records laid with SCRATCH-ALLOT become CWORK buffers
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T20:02:23.355837+02:00"
---

Problem: 63 places lay storage with `create NAME … SCRATCH-ALLOT`, which states neither a type nor a size the checker knows: src/lib 46 (process-tree.f 11, line-editor.f 6, net/http-static.f 6, pty-harness.f 5, process-pty-io.f 4, two each in process-env.f, pty.f, task.f, secret/dir.f, codesign.f, one each in fs.f, process-argv.f, process-cwd.f, os-file/windows.f), src/core 9 (compile-reads.f 5, requires.f 2, include.f, rejection.f), src/habu/profiler.f 2, one each in src/arch/wasm/link.f, src/compiler/workspace.f and src/os/env-base.f, and tools 3 (lsp-core.f, lsp-defs.f, lsp-diag.f). Most are byte buffers. The typed forms are `TYPED-VARIABLE V t SCRATCH-ONLY`, `n TYPED-BUFFER B t SCRATCH-ONLY` and `n SCRATCH-BUFFER: B`. Acceptance: a place that holds cells or a record states its type, a byte buffer is a SCRATCH-BUFFER:, and only layouts the system fixes, files loaded before those forms exist and the defining words themselves keep SCRATCH-ALLOT; each changed file's own test passes. Depends: none. Claim: unassigned.
