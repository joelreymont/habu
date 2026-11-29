---
title: Name the path an uncaught open failure could not open
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T13:52:42.588406+01:00"
---

Problem: src/lib/fs.f throws E-FS-OPEN (:594, :636, :713, :781, :802, :818) with no record of the path or the OS's reason, so an uncaught one prints only 'a file, directory or pipe could not be opened' at the program's outermost word: test/install-e2e.f:294 for a missing bin/hb.map, which it copies at :80-82, and the reader has to search the program for the file. Acceptance: an uncaught E-FS-OPEN from an FS word prints the path it could not open and the OS's reason beside the throw site, and a successful open does no extra work. Depends: none. Claim: unassigned.
