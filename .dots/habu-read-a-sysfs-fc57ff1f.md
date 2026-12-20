---
title: "Read a sysfs file whole with FS:READ-FILE+"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T14:22:54.220020+01:00"
---

Problem (fs.f review probe, 2026-12-20): FS:READ-FILE+ on /sys/devices/system/cpu/online (stat size 4096, content 5 bytes) throws E-FS-IO, as on every sysfs attribute file, though its doc says it appends the whole regular file; READ-FILE+ reads a file whose stat size is 0 (procfs) to its end and any other by READ-SIZED's stat size, which sysfs does not keep. Acceptance: READ-FILE+ appends a sysfs file's content whole, a regular file that changes size while read still throws E-FS-IO, decided by what the host reports (not by path), with a test on a sysfs file where the host has one. Depends: the fs.f reasons commit (kwtvkvrokuvs) landing. Claim: unassigned.
