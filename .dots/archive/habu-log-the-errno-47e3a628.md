---
title: "Log the errno of an HTTP connection's failed task call"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:18:05.176811+01:00"
closed-at: "2026-12-22T19:20:54.270351+01:00"
---

Problem (descriptor-bound RCA, 2026-12-22): src/lib/net/http.f REPORT-FAILED (~658) and REPORT-UNSTARTED log only a throw's code, so a connection whose task queue could not be made logs 'a thread, semaphore, sleep or queue call failed' with its EMFILE hidden, although FS:ERRNO holds it after E-TASK-THREAD (src/lib/task.f:214-222; the HTTP client reads it, src/lib/net/httpc.f:673). Acceptance: an HTTP connection or start that fails with E-TASK-THREAD logs the errno's name and text with the code. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-httperrno
