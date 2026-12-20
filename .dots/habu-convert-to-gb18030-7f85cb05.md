---
title: Convert to GB18030 without hanging on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T18:25:26.227314+01:00"
---

Found by SWAI lane stderrfold (2026-12-20) on PULSAR (Windows, installed hb bc961b4c): in a Habu process, WideCharToMultiByte(54936, 0, L"a", 1, buf, 16, NULL, NULL) never returns (0 ms CPU over 4 s; thread states Wait/Unknown and Wait/EventPairLow), while the same call under 1252 and 936 returns 1 at once, IsValidCodePage(54936) returns 1, and LoadLibraryA("C_G18030.DLL") returns at once. With LoadLibraryA("C_G18030.DLL") first, the call returns 1 (byte 0x61) at once. .NET 10 makes the same call on PULSAR and answers. So the deadlock is in WideCharToMultiByte's on-demand load of the NLS conversion DLL inside a Habu process (loader lock or runtime state). Reproducer (requires string, fmt, fd, ffi-abi only; one step per fresh process, argument g18030 hangs, both does not): /tmp/stuart-gb18030/repro.f; cross-build with hb-build --target windows-x86-64 and run on PULSAR. Fix the cause in Habu's Windows runtime; swai's console writer (SWAI 'Encode stderr text as .NET's console does') converts by the console code page and adds a 54936 test once this is installed.

Cause (lane jb-gb18030, 2026-12-20): KERNELBASE holds its code-page table SRW lock (gTblPtrsLock) while it loads a 5xxxx code page's DLL (C_G18030, C_IS2022); that DLL needs ucrtbase, which a Habu process has not loaded, so ucrtbase starts under the lock and its LCMapStringEx takes the same lock on the same thread: a Windows defect. GetCPInfo(Ex) hang the same way; no supported Windows initialization avoids it.
Joel 2026-12-20 (via Jarvis): keep process startup and generic FFI unchanged; use a supported conversion path for the Habu and swai callers that need these encodings; prefer an existing encoder; no general codec framework; unrelated direct Windows API calls are outside this change; no Microsoft report.
Acceptance: the Habu and swai callers that encode GB18030 (and ISO-2022 where needed) do so through an existing supported encoder that does not take KERNELBASE's code-page path (first candidate: Windows' ICU, icu.dll ucnv_*; confirm on pulsar it converts 54936 in a Habu process without hanging), with a test on pulsar; startup and FFI unchanged.
