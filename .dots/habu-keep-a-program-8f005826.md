---
title: "Keep a program's source text read-only"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:27:56.425245+01:00"
---

Problem: the interpreter holds a file's text in a writable anonymous map (src/core/include.f PUSH ~2300, ~2360), and a program reaches those bytes through parse-name's address, so a word can rewrite source the interpreter has yet to read or will read again. In hb --check a skipped word's writes are missing, so the check judges other text than the load: /tmp/jerry-chk21/self3.f (a skipped word blanks the next line's backslash) gives check rc 0, load rc 70 E-MISMATCH; self1 does the same for text already read. Acceptance: once a frame's text is filled, its pages are read-only to the program, so no load or check ever reads text a program wrote; self3 and self1 judge the same text in --check and --load; the suite passes. Depends: none. Claim: unassigned.
