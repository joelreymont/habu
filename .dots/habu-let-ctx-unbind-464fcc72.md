---
title: Let CONTEXT-UNBIND wait out a busy entry
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:39:49.461476+01:00"
---

TASK:CONTEXT-UNBIND (src/lib/task.f, after CONTEXT-BIND) throws E-TASK-STATE when it meets CB-BINDING-BUSY, the short window in which a bind, unbind or task end on the same slot reads the entry. FFI-CALLBACK:UNBIND (src/lib/ffi-callback.f:227) is a real caller and cannot act on the throw; task-test's TASK-TEST-BIND-PAIR retries around it since b437b85a, and before that it hung in 4 of 4 PULSAR runs (task-test hunt, 2026-12-20). Acceptance: an unbind that meets BUSY waits for the entry to settle and then unbinds; BIND-PAIR passes without its retry on PULSAR and Linux.
