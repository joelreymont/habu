---
title: "Sleep while a Windows child's stdin pipe is full"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T14:27:02.839382+01:00"
closed-at: "2026-12-02T18:30:21.175026+01:00"
---

Problem: process.f RUN-STDIN-CAPTURE-LOOP (:956-966) spins on Windows while a child does not read its stdin: os-file/windows.f PIPE-REVENTS always reports POLLOUT for a pipe's write end, and a marked WRITE that would wait answers EAGAIN, so POLL never sleeps. Acceptance: on Windows a capture whose child stops reading stdin sleeps in POLL until the child reads or the deadline passes, and closing the write end loses no accepted byte. Depends: none.
