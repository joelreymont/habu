---
title: "Write section headers ELF tools need"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.208272+01:00"
---

Problem: patchelf aborts on every Linux program hb links (patchelf --set-rpath on bin/hb: assertion `lastReplaced + 1 < shdrs.size()` in rewriteSectionsExecutable). src/os/linux/elf.f writes section headers only for the build note, .dynstr and .dynamic, with .shstrtab before .dynamic in the file, so .dynamic is the last section by offset and patchelf finds no section after the ones it moves; with .shstrtab moved to the file's end (tried on a copy) it passes that point and stops at "cannot find section '.hash'": it finds a program's parts by section headers ld always writes. Acceptance: patchelf --print-rpath and --set-rpath on a program hb links succeed and the patched program runs; readelf -a reports no warning; by a test. Depends: habu-let-a-linux-3602acf1. Claim: unassigned.
