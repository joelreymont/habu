---
title: "End a task's forked child as a program ends"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:56:53.137270+01:00"
closed-at: "2027-01-02T07:58:09.813878+01:00"
---

Problem: a task calls PROC-FORK:CHECKED; in the child a throw nothing catches reaches the task body's own catch (src/lib/task.f, where END-CODE! keeps the code for a joiner the child does not have), the thread returns and the process exits 0, so the parent reads success. A memory fault before ERROR:CHILD-TOP ends the same way. Acceptance: in a child forked by a task an uncaught throw prints its record and exits with its status, as in a child the main thread forked; a body that returns exits 0. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/jb-childend.
