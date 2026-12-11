---
title: Root a kernel inputs log at the tree it keys
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:45:06.572826+01:00"
---

Problem: tools/hb-build-core.f KERNEL-PATHS (:557) keys <out>/obj/<stamp>/<profile>/kernel/<engine root>/kernel-engine.inputs by SOURCE-ROOT:ENGINE$, but the log it writes is rooted at the build's cwd. test/exit-hook-test.f RUN-BUILD-IN (:130) runs hb-build from a temp dir with HABU_OUT shared, so it replaces the tree's log with one rooted at ./tmp/.../exit-hook-XXXX that does not hold from the tree root (against hb-build-core.f:715-717); when that lands between link-run's KERNEL-BUILD and READ-LR, test/compiler/link-run.f:305 'the fresh inputs log holds' fails (full suite on neubau, 5f2f3661; passes alone). Reproducer: in a workspace with an engine as bin/hb, `bin/hb --load test/run.f -- exit-hook`, then the kernel-engine.inputs under .out/obj holds records under /tmp/.../exit-hook-XXXX and LINKER:INPUTS-HOLD? of it from the tree root is false. Acceptance: a build from any cwd writes a log that holds read from the root it is keyed by (or keys it by what it is rooted at); the reproducer's log holds; link-run and exit-hook pass run together. Depends: none.
