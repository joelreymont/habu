---
title: Convert COM strings as WTF-8
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:20:46.173502+01:00"
---

Problem: src/lib/com.f BSTR> and DESCRIBE decode UTF-16 strictly (APPEND-BSTR) and >BSTR encodes strictly, so a BSTR holding a lone surrogate throws UTF16:E-UTF16 (a failing call's E-COM becomes E-UTF16) and a name OS-FILE answers as WTF-8 cannot round-trip; >BSTR also leaves its UTF-16 staging vector in the caller's arena until release. Acceptance: BSTR>, DESCRIBE and >BSTR convert through UTF16's WTF-8 words (lane wtf1), >BSTR stages in heap storage freed after SysAllocStringLen, and a lone surrogate round-trips through >BSTR and BSTR> on pulsar. Depends: UTF16 WTF-8 words. Claim: unassigned.
