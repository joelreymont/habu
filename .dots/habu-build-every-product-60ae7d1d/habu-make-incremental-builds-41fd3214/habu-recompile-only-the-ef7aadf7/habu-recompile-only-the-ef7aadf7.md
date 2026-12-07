---
title: Recompile only the files that use a changed word
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T10:47:01.501718+02:00"
---

Problem: a file that computes a number from the data layout at top level keeps it in its object when an earlier file's data grows, so a warm build differs from a cold one. s.f is `create A-BUF 8 allot`. mid.f is `create MIDB 8 allot`. f.f is `require s.f` and `here A-BUF - constant M`. r.f requires s.f, mid.f and f.f and has `: MAIN ( -- ) MIDB drop M . cr ;`. Build r.f, change mid.f's 8 to 64 and build again: the warm program prints 88, a cold one 144.

Cause: M is the distance between two addresses in different files, and nothing ties f.f to the file between them. f.f names A-BUF, which did not change, and runs `here`, which is hb's own record: RAN-RECORD (src/habu/linker.f:1312) skips every record below FIRST-REC. No pointer is stepped or read through, so rejecting a read past a record's end does not cover this.

Acceptance: the program builds warm to what a cold build gives, and so does the form that hides the subtraction in a word, `: OFF ( -- n ) here A-BUF - ;` and `OFF constant M`. One dependency rule covers every file that reads the layout at top level, not a list of words; test/file-objects.f holds both forms.

Depends: a design of that rule. Open children: habu-a-link-s-1b847f18, habu-a-store-brings-1ba604bf, habu-three-stored-hooks-5f1d6294 and habu-name-a-file-1ce8f6b8. Claim: unassigned.
