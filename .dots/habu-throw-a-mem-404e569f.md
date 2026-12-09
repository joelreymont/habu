---
title: Throw a memory fault on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:01:55.560455+01:00"
---

Problem: the Windows vectored handler (src/os/windows-x86-64/boot.f FAULT-STUBS,) handles only a fault inside DATA (commit on touch) and passes every other access violation to Windows' default, so a load through a bad address in Habu code kills the process with no record, where Linux and macOS write the E-MEMORY-FAULT record and throw 110 (test/memory-fault.f). Acceptance: test/memory-fault.f passes on Windows. Depends: none. Claim: unassigned.
