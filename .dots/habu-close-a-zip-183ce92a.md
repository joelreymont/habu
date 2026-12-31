---
title: Close a ZIP member without unpacking its rest
status: open
priority: 3
issue-type: task
created-at: "2026-12-31T18:33:16.350374+01:00"
---

Problem: ZIP:CLOSE-ENTRY (src/lib/zip.f, CLOSE-IN-CHECKED) unpacks and checks what a caller left unread, so one that needs a member's first bytes, as a reader that tells a file's format does, pays for all of it: a member of 1 GiB unpacked costs its whole inflation. Acceptance: a caller can leave a member it has read enough of at the cost of what it read; one that reads to the end still gets the CRC checked; the two are told apart in the words' docs. Depends: none. Claim: unassigned.
