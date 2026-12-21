---
title: "End a store gate's halt deferral whatever throws"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T02:27:01.750685+01:00"
---

Problem: src/lib/db.f GATED (:297-299) and GATE-HELD (:512-514) run TASK:DEFER-ENTER then TASK:GET before their finally, and their cleanup runs TASK:RELEASE before TASK:DEFER-LEAVE; GATE-ENTER/GATE-EXIT (:2395-2396) split the same pair, and SETTLE (:4330-4333) runs FREE-CLIENT before DEFER-LEAVE. A throw from GET or RELEASE (E-TASK-THREAD from TASK-RC0, task.f GET/RELEASE) or from the cleanup leaves the task's defer depth raised, so no halt is served on it again; UNPIN's 'Never throws' (:591-600) is false. Acceptance: every DEFER-ENTER in db.f is left on every path, a gate held only after its GET returned and released whatever its body throws; GATED and GATE-HELD are one word if they can be; comments true; db tests pass. Depends: none. Claim: unassigned.
