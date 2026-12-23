---
title: "Free a task's watch table when the task ends"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T08:29:01.328020+01:00"
closed-at: "2026-12-23T09:50:30.492171+01:00"
close-reason: "REGION-RELEASE frees the region's watch table before BLOCK-HEAP:RELEASE (src/lib/task.f)"
---

Problem: src/habu/debug-watch.f keeps a thread's watch table in its region's heap; a task that watched and ends without DEBUG:BPW-CLEAR leaves the block in the heap its release hands to the next claimer (TASK-REGION-FIT / BLOCK-HEAP:RELEASE, src/lib/task.f), so repeated tasks that watch grow that heap (AGENTS.md: work runs on its own task and gives back what it takes). DEBUG does not load task.f. Acceptance: a task that watches and ends gives its table back, by a test that counts the heap's taken blocks over repeated such tasks (test/heap-remote.f). Depends: none. Claim: unassigned.
