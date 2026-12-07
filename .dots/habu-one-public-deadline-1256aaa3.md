---
title: One word for the time left before a deadline
status: open
priority: 2
issue-type: task
created-at: "2026-11-04T19:43:36.639842+02:00"
---

Problem: "the milliseconds left before a mono-ns deadline, rounded up" is written out privately in about a dozen places, each with its own answer for a passed deadline and for one no clock reaches: in src/lib, process.f LEFT-MS, pg.f LEFT-MS and REMAINING, serial.f and serial-xmodem.f REMAINING, net/tcp4.f LEFT-MS, net/ws.f and net/http-request.f REMAINING, net/httpc.f, net/model.f, aio.f and fd.f inline, and os-file/windows.f LEFT-MS; and in Maki, src/project-job.f LEFT, src/job.f LEFT-MS and src/tool.f WAIT-RUN. TIME:DEADLINE makes the deadline; nothing public reads it back. Copies that rounded down woke a poll up to a millisecond early.

Acceptance: `TIME:LEFT ( n -- ms )` answers 0 for a passed deadline, TIME:FOREVER for one no cell holds, and what is left rounded up otherwise, with one test that a wait for it reaches its deadline. Every copy in src/lib uses it, a host's own cap on one poll staying beside that poll, and PROCESS:LEFT-MS is gone. Maki and Tender, which calls PROCESS:LEFT-MS in test/corpus.f, are told before the install that has it.

Depends: habu-give-one-meaning-d309930d (the wait words take one meaning of a window). Claim: unassigned.
