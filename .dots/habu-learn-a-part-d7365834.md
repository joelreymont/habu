---
title: "Learn a part's stores without copying data"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.412353+01:00"
---

Problem: src/habu/linker.f COPY-BELOW copies, and FIND-STORES and CHECK-EARLIER compare, every touched cell and every record below the part being compiled, once per compiled part, so their work grows with parts times data (about 1.2 ms per part at the end of hb's own build; 13.7 percent of a cold Maki build before the copy was kept across parts). Write-protecting earlier data and copying a page at its first write is ruled out: a system call that writes into a protected page fails with EFAULT instead of faulting, so compile-time code that reads a file into an earlier file's buffer would fail only in a build. Marking each store is the store guard ed77a82f deleted (13 to 14 percent of a build; AGENTS.md: no runtime checks). Kernel write tracking (userfaultfd write-protect in async mode with PAGEMAP_SCAN, Linux 6.7 and later) names the pages written since the last scan but has no macOS counterpart. Acceptance: a part's stores into earlier data found at a cost that does not grow with the data below it, on every host the build runs on, finding every store FIND-STORES finds today; cold Maki and engine builds measured before and after; warm equal to cold. Depends: none. Claim: unassigned.
