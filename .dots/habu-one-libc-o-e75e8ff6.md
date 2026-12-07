---
title: "Use FD:O-NONBLOCK in two tests"
status: open
priority: 2
issue-type: task
created-at: "2026-10-30T11:22:13.804090+02:00"
---

Problem: the O_NONBLOCK bit that fcntl takes (4 on macOS, $800 on Linux) has one library definition, src/lib/os-file/posix.f:242, exported as FD:O-NONBLOCK (src/lib/fd.f:77), but two tests keep their own copy: test/http-accept-starved.f:39 (O-NONBLOCK) and src/lib/fs-test.f:1031 (NONBLOCK). FS:O-NONBLOCK (src/lib/fs.f:47) is a different value, 4 everywhere, for the open primitive, so a bare O-NONBLOCK in fs-test.f can bind to it, and its F-GETFL test at :1152 would then pass on Linux without testing anything. Acceptance: both tests use the library's word, named in full as FD:O-NONBLOCK, and the copies are gone; the comment at FS:O-NONBLOCK says why the two words exist; the two tests pass. Depends: none. Claim: unassigned.
