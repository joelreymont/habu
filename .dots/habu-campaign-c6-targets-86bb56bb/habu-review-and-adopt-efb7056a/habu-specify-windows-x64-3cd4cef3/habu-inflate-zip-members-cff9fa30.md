---
title: Inflate ZIP members through ZLIB
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.174045+01:00"
closed-at: "2026-12-02T19:11:09.601306+01:00"
---

Problem: src/lib/zip-ffi.f opens libzip for every compressed member, though Habu parses ZIP framing itself (zip-raw.f) and ZLIB already inflates; a Windows app ships libzip.dll and its five imports. Joel 2026-12-02 approved dropping libzip: ZIP inflates deflated members through ZLIB on every target; a bzip2, lzma or zstd member is rejected with ZIP:E-READ. Acceptance: no libzip row in the tree; the zip tests and zen's and tender's suites pass on Linux; a windows-x86-64 program reads a deflated docx on pulsar with only zlib1.dll. Depends: none. Claim: unassigned.
