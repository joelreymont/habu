---
title: "Settle fs-test's unsearchable walk on Windows"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:44:53.997888+01:00"
closed-at: "2026-12-19T22:49:00.000000+01:00"
close-reason: "POSIX-only: os-file/windows.f makes a mode only the read-only attribute (HANDLE-MODE), with no search bit; on Windows the walk reaches kept.txt, asserted. The Windows meaning of the mode words is beside FS:CHMOD-MODE and in docs/forth.md Files. PULSAR fs-test: only F122 (habu-probe-a-free-43605290) fails"
---

FS-TEST-UNSEARCHABLE-WALK (fs-test.f:379 at 27466037, from FS-TEST-THROWS) chmods a directory 0644 and expects the walk to throw E-FS-STAT with FS:ERRNO 13; on Windows it throws nothing (T case 17, F131, F132; stuart-fsgate run on PULSAR, 2026-12-19, /tmp/stuart-fssearch/logs2/pulsar-diag.log). Windows has no search bit. Acceptance: decide from Habu's documented meaning of FS's mode words on Windows whether the check is POSIX-only or os-file/windows.f is wrong, write that meaning where FS documents its mode words, and make fs-test pass on PULSAR.
