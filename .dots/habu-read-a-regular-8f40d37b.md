---
title: Read a regular file whose size reads 0 to its end
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T11:32:57.272387+01:00"
---

Problem: FS:READ-FILE+ (src/lib/fs.f, through OPEN-SIZED and READ-SIZED) appends 'the whole regular file' by its stat size, but a /proc file such as /proc/self/cmdline is a regular file whose stat size is 0: it reads 0 bytes, then finds more and throws E-FS-IO (-2105). Reproducer /tmp/kzi/headpid/t1.f on spark: hb --load t1.f gives E-FS-IO, rc 85. A kept tool needs it to read a process's command line (Tender's neubau-headless.f, stopping only its own Chromium). Acceptance: READ-FILE+ appends the whole content of a regular file whose stat size is 0 or smaller than its content, reading to end of file; a file that grows past its size while read behaves as today for a file of nonzero size unless the comment says otherwise; a regression test fails without the change. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-readproc.
