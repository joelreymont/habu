---
title: "Lay C records by the target's data model"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:48:38.293220+01:00"
---

Problem: Habu records are whole cells, so a binding writes C field widths and offsets by hand per target: src/lib/zlib.f:36-53 zstream declares uLong fields as n, which is right on LP64 but not on Win64, where uLong is 4 bytes and z_stream is 88 bytes, so deflateInit2_/inflateInit2_ reject the size (ZLIB:E-ABI on windows-x86-64 with zlib1.dll); src/lib/os-file/posix.f LIBC-MODE@, LIBC-NLINK@ and the like carry stat offsets per target. Joel 2026-11-11: a program states types, never widths the language knows. Acceptance: a binding declares a C record by C field types and the target's data model sets widths and offsets; zlib.f's z_stream is declared that way and its deflate/inflate round trip passes on windows-x86-64 and linux-aarch64. New public words are Joel's to name. Depends: none. Claim: unassigned.
