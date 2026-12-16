---
title: Move pages in macOS mremap instead of copying
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:34:53.896162+01:00"
---

Problem: macOS's mremap (src/os/macos-aarch64/sys.f near :205-230, "Darwin has no mremap") maps a new range, copies and unmaps, so every grown mapping (dynamic buffers, checker arenas) holds two copies on macOS; Darwin's mach_vm_remap (already imported, src/os/macos/macho.f :63-64, used by REGION-REMAP src/habu/habu1.f near :2590-2617) can move the pages. Acceptance: macOS mremap moves the first min(old,new) bytes with mach_vm_remap (failure leaves the mapping as it was; BMREMAP keeps the address across the call); test/dynamic-buffer.f, test/memory-hook.f and the fork tests pass on a macOS host. Depends: a macOS host to test on.
