---
title: Name versioned libraries on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.198238+01:00"
closed-at: "2026-12-02T18:47:34.772741+01:00"
---

Problem: VERSIONED-LIBRARY is rejected for a Windows target (ffi-abi.f VERSIONED-REJECT), so curl.f, font.f, svg-pdf.f and the apps' own selections need a per-target split; sqlite.f names a DLL Windows already ships as winsqlite3.dll; png.f names the MSVC libpng16.dll. A Windows app ships the MinGW-w64 DLLs it opens beside its .exe; Habu ships none. Acceptance: VERSIONED-LIBRARY base v names lib<base>-<v>.dll on Windows; sqlite.f selects winsqlite3.dll; png.f's MSVC line goes; docs/bootstrap.md names the DLLs the Windows library tests open; on pulsar a program with VERSIONED-LIBRARY curl 4 prints curl_version. Joel 2026-12-02 allowed prebuilt MSYS2 DLLs downloaded to spark scratch and copied only into a C:\habu-run run directory, never installed. Depends: none. Claim: unassigned.
