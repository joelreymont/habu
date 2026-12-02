---
title: Install Habu on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.638534+01:00"
---

Problem: tools/install.f:247 calls FS:MAKE-SYMLINK, which a windows-x86-64 build does not lay, so install.f does not build for Windows. Acceptance: hb.exe installs itself on pulsar's Windows side from a qualified tree, the installed tree byte-identical to the candidate. Depends: none. Claim: unassigned.
