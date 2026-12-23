---
title: One crash-handler arrangement
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.179913+01:00"
---

Problem: arm64 keeps its crash handler, signal stub, sample entry, fault records and die lines in crash.f, emitted from the kernel's runtime sections; x86-64 splits them over crash-x64.f (X64CRASH), arch/x86-64/fault.f (X64BOOT) and the seam's boot.f, emitted after the kernel (x86-64/boot.f:159 HANDLERS). Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: both arches hold handler, stub, sample entry and records in one arch crash file emitted from the kernel's runtime sections, with OS facts in the seam's fault-frame.f; engines byte-identical or the difference explained. Depends: habu-arm64-s-os-3548b268. Claim: unassigned.
