---
title: Append UTF-16LE as WTF-8 to a vector
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T03:06:30.725876+01:00"
---

Settled (stuart, 2026-12-20, long-term rule; reported to Joel as a fact): new public UTF16:APPEND-LE>WTF8 ( str ^VEC:vector<u8> -- ) beside APPEND-LE>UTF8 (src/lib/utf16.f:189): appends LE>WTF8's text of the UTF-16LE bytes to the vector (an odd byte length is E-UTF16, as LE>WTF8). It replaces the grow-by-3-per-unit, LE>WTF8, resize idiom copied at src/lib/com-dispatch.f:181, src/lib/com.f:313, src/lib/registry.f:113 and tools/com-bind-lib.f:520, and in SWAI at nine sites (SWAI-re-implement-swai-66d90770 lists them once installed). Span writers (os-file/windows.f:490, registry.f:148) stay. Acceptance: the word, utf16-test cases (empty, ASCII, a pair, a lone surrogate, odd length, appended after existing bytes), the four Habu copies replaced, fixpoint, the utf16 and com suites pass.
