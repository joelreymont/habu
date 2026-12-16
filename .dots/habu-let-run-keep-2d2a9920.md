---
title: "Let RUN keep a stream's head without failing"
status: active
priority: 2
issue-type: task
created-at: "2026-12-16T12:16:48.275705+01:00"
---

Problem: src/lib/process.f RUN captures a piped output into a span and, on a byte past it, kills the child's tree and throws E-PROC-STDOUT-CAPACITY or E-PROC-STDERR-CAPACITY, so a caller that wants only the start of a tool's message (Tender's tenderd/builds.f UNIT-START, keeping what systemctl start says) loses the tool's exit status, and with it whether the tool did its work, whenever the tool says more than the span holds. Acceptance: a new stdio choice of RUN keeps an output's first span-length bytes, reads and drops the rest, never throws a capacity error and answers the child's real status; src/lib/process-test.f shows a child writing past the span exiting with its own status and the head kept. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/head-capture.
