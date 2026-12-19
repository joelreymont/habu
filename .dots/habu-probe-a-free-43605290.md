---
title: Probe a free fd on Windows in fs-test
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:44:53.984445+01:00"
closed-at: "2026-12-19T22:52:00+01:00"
close-reason: "FS-TEST-FREE-FD opens OS-FILE:NULL-PATH; the leak checks compare the probe on POSIX only, and on Windows assert that it opens a real handle"
---

fs-test.f's FS-TEST-FREE-FD (:892 at 27466037) opens /dev/null, which gives a negative fd on Windows, so FS-TEST-RACED-REJECTION's 'before 0 >= FS-TEST-TRUE' (F122, :1043) fails there and WALK-THROW-CLOSES's 'FREE-FD before FS-TEST=' passes without checking anything (stuart-fsgate run on PULSAR, 2026-12-19, /tmp/stuart-fsfreefd/logs2/pulsar-diag.log). Acceptance: the probe opens a file that exists on every target, so F122 passes on Windows and the fd-leak checks mean the same on every target.

Settled (stuart-fsfreefd, 2026-12-19): the probe opens OS-FILE:NULL-PATH, the null device on every target (os-file/posix.f:209, os-file/windows.f:626). The leak checks cannot mean the same on Windows: there a descriptor is a HANDLE (os-file/windows.f:5-7) that a close lets Windows reuse (:38-39) but that need not be the lowest free value, which is what POSIX open(2) answers and the probe rests on. FS-TEST-SAME-FD compares the probe with its earlier value on POSIX and on Windows asserts only that it opens a real handle, so the case numbers stay the same on both. PULSAR, hb.exe of master's predecessor with this tree's src/: F122 passes; T case 17, F131 and F132 still fail, left to habu-settle-fs-test-94d51c17.
