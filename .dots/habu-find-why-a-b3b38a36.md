---
title: Find why a Windows program carries 98 KB more zero data
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:54:40.220583+01:00"
---

Problem: a windows-x86-64 program of src/lib/ffi-abi.f and one FUNCTION: (test/compiler/windows-x86-64-build.f VERSIONED-SRC) grew from 225,280 bytes on a4681396 to 323,584 on aeeaef46, all in its zero data (112,136 to 210,800 bytes, by hb-build --size-report); its code is the same 44,725 bytes, and the same program for linux-arm64 is 111,392 bytes on both. c773fe6b, which loads src/lib/time-cpu.f into the engine (tools/hb-build-core.f), is the one change since a4681396 to what the engine loads. Acceptance: the zero data the growth adds is named with the change that adds it, and a Windows program carries in its file no zero data it does not use. Depends: the Windows step (Windows work is set aside). Claim: unassigned.
