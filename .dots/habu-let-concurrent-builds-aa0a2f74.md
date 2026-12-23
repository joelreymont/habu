---
title: Let concurrent builds publish a content-named end file
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.225320+01:00"
---

Problem: tools/hb-build-core.f WRITE-CHANGED (:159) publishes a program's hash-named end file with PUBLISH-CACHED, which always replaces, so a concurrent build that found it missing renames an identical copy over the inode another build is reading, and that build stops with E-UNREADABLE-SOURCE "changed while it was read" (reproduced: a rename over the path moves the open inode's ctime too, so no reader-side stamp can tell it from a write). Acceptance: a missing content-named end file is published without replacing; a concurrent build that loses the race keeps the one there; two concurrent warm builds of one program in one out root both succeed. Depends: none. Claim: unassigned.
