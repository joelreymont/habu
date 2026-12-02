---
title: Wait on console and inherited pipes on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:35:40.432909+01:00"
---

Problem: src/lib/os-file/windows.f POLL treats a console or other character device as always ready, so a wait on console stdin wakes at once, and it cannot wait on a synchronous pipe it did not make (an inherited stdin): it answers -EINVAL. Acceptance: a windows-x86-64 program polling console stdin sleeps until a key, and one polling an inherited pipe stdin wakes when the parent writes; both match linux-x86-64's output on pulsar. Depends: none. Claim: unassigned.
