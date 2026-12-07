---
title: "Say entry, not row, for a table's entries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:39:00.913966+01:00"
---

Problem: Joel called "rows" jargon ("what the fuck are rows? ... what is this in human english?"). The x86-64 and Windows code still says row for a table's entry or a record: the X64KERNEL words across src/habu/kernel-x64.f, src/os/linux-x86-64/rows.f and src/os/windows-x86-64/rows.f (the files' own name included) and their kernel.f and kernel-object.f citers; comments in src/os/linux-x86-64/boot.f, src/os/windows-x86-64/sys.f, src/habu/crash-x64.f, src/habu/t0-x64.f and src/arch/x86-64/icode.f; and the Windows libraries src/lib/aio/windows.f, src/lib/os-file/windows.f, src/lib/os-process/windows.f and src/lib/os-socket/windows.f. Both targets are shelved (Joel), so these renames can be built and checked only when that work resumes. Acceptance: no comment or name in src/ or tools/ says row or rows except a database, query-result, CSV or text-grid row, a matrix row, a line read in columns, or the checker's stack-effect rows; renamed words keep every caller building on x86-64 and Windows; the suites of the touched files pass there. Depends: x86-64 and Windows work resuming. Claim: unassigned.
