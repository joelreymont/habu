---
title: Let a Linux program find the libraries beside it
status: active
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.199671+01:00"
---

Problem: a Linux program hb links finds its shared libraries only through LD_LIBRARY_PATH (src/os/linux/elf.f writes PT_DYNAMIC with no run path), so Zen's release, which carries lib/ beside bin/, needs it set in the unit and every hand-typed command (carl, norbert); macho.f already writes run paths on the Mac. Acceptance: every Linux program hb links carries DT_RUNPATH $ORIGIN/../lib, and a program with a library in ../lib runs with LD_LIBRARY_PATH unset, by a test that fails before. Depends: none. Claim: agent=jerry-worker workspace=.jj-ws.noindex/jb-runpath.
