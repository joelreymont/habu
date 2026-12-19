---
title: "Import ntdll's NtQueryInformationFile in Windows images"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:20:53.883235+01:00"
---

OVERLAPPED?, (rows.f) looks the function up with GetModuleHandleW and GetProcAddress on every core read and write, because pe.f imports from KERNEL32.dll alone and the kernel object's PE import list names no DLL (kernel-format.f:21, kernel-object.f:204). Fix: the kernel object names each PE import's DLL (a layout change, built with a stage); pe.f writes a descriptor, a lookup table and an IAT run for each DLL; IMPORT-SLOT answers ntdll's slots past KERNEL32's null cell; OVERLAPPED?, calls `s" NtQueryInformationFile" 5 WIN-CALL,`; the GetModuleHandleW import, WIN-CALL-R10 and the two name strings go. Acceptance: rows-test passes on PULSAR, and the per-call saving is measured there before and after. This changes a saved format.
