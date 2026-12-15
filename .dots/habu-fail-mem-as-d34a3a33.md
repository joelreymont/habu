---
title: Fail MEMORY as an assertion, not a process fault
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T09:35:22.207019+01:00"
---

Problem: test/browser/memory.f MEMORY throws E-PROC-OUTPUT when host-cli's output lacks its memory line, and that code's help describes a child's pipe or descriptor failure, so a host-cli run whose lines came out of order (the inflate race, 2026-12-15) read as an I/O error. Acceptance: MEMORY's caller fails a labelled test assertion that shows the output it read when no memory line ends it; no process-I/O code is thrown for it; a case shows the message. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/memory-line.
