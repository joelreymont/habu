---
title: Run Windows programs in the test suite
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T11:05:19.042296+01:00"
---

Problem: no test runs a windows-x86-64 program (test/compiler/windows-x86-64-build.f only builds them), so Windows-only defects, such as a KERNEL32 call failing on an uncommitted DATA page (habu-a-windows-foreign-4daafce5), are found only by hand on pulsar. Acceptance: on an x86-64 Linux host under WSL with Windows interop and a directory Windows may run programs from, named to the suite, the windows-x86-64 tests run the programs they build and compare their output; elsewhere those cases are switched off by platform; one case reads a file into a freshly allotted buffer. Depends: none.
