---
title: State the cause of a ZIP file fault
status: open
priority: 4
issue-type: task
created-at: "2027-01-01T20:10:53.415261+01:00"
---

Problem: src/lib/zip.f throws a bare E-FS-IO, with no errno and no path, where reading the source, closing it, mapping the snapshot or unmapping it fails (SOURCE-STEP, CLOSE-SOURCE-FD, SNAPSHOT-PARSE and two more), so a program that failed to open an archive cannot say whether the disk, the file or memory was at fault. A write states its errno (FD:WRITE-FULL). Zen met such a fault on a full disk with no reason. Acceptance: each of them states the system's reason and the archive's path as FS:OPEN-FAIL does; a test sees one. Depends: none. Claim: unassigned.
