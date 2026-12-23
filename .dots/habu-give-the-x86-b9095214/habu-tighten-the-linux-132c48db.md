---
title: "Tighten the linux-x86-64 seam's guard"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.362513+01:00"
---

Problem: the linux-x86-64 seam files guard HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET (sys.f:25, boot.f:8, fault-frame.f:7, kernel.f:6, proc-control.f:16, proc-watch.f:3, rows.f:17), admitting macOS and any arch so tests on arm64 hosts can assemble x86-64 seam code. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: the guard is HB-TARGET-LINUX? HB-TARGET-X86-64? and, as arm64's seams have theirs. Depends: habu-test-x86-64-28738105. Claim: unassigned.
