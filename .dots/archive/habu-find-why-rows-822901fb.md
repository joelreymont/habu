---
title: "Find why rows.f's check answers a duplicate OS-WRITE,"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-20T00:51:41.836178+01:00"
closed-at: "2026-12-20T01:41:18.207954+01:00"
close-reason: "A check runs for the host and no seam file stated its targets: on linux-aarch64, windows-x86-64/rows.f required src/habu/crash-x64.f, whose src/arch/x86-64/rt.f loads linux-x86-64/sys.f under HB-TARGET-LINUX?, then windows-x86-64/sys.f, whose OS-WRITE, was a duplicate. Each seam file now states its targets with ?TARGET on its first code line, so a check of rows.f off Windows stops there with E-TARGET; test/seam-target-test.f checks every seam file."
---

tools/check.f on src/os/windows-x86-64/rows.f answers E-DUPLICATE-DEFINITION on OS-WRITE, (src/os/windows-x86-64/sys.f:136) on spark (linux-aarch64), at master 15d5013d and with the read-map change alike (read-map lane, 2026-12-20). A file another target builds should be refused with E-TARGET or checked for its own target, not fail on a duplicate. Not yet known: whether hb --check answers the same, and which definition the check meets first. Acceptance: the cause named as path:line, and a check of rows.f on a non-Windows host answers as the settled check rule says.
