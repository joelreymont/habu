---
title: "Answer a cross-build's top-level file operations right or reject them"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T14:31:51.126409+01:00"
---

Problem: a cross-build runs top level on the build machine, but OS-FILE/FS words choose constants and layouts by the target (docs/xcomp.md: data words answer target facts) and some reach host primitives: cross-building for macos-aarch64 on Linux, OS-FILE:AT-NOFOLLOW answers 32 and AT-CWD -2 at top level, and a top-level FS-LIST:EACH misreads the host's getdents64 records as macOS's (E-FS-LIST-ENTRY, or a silent misread); a top-level temp directory leaks when the build fails because its removal (REMOVE-TREE: OS-FILE:STAT-AT/OPEN-AT/UNLINK-AT, src/lib/fs-mutate.f:229) is target-only. Trace: /tmp/jerry-bugs/rca-rejected-tempdir-result.md. Acceptance: a settled design; every top-level file operation in a cross-build answers with the build machine's facts or is rejected statically by name at the program's line; the temp-directory reproducer leaves no directory; tests. Depends: none. Claim: agent=jerry (design running).
