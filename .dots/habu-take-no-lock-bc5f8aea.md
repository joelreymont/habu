---
title: Take no lock to make a descriptor
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T11:48:07.318392+01:00"
---

Problem: FD-LOCK:WITH (src/lib/fd-lock.f) makes creating a descriptor and marking it close-on-exec one step against a fork in another task, and nothing forks and goes on any more: a start keeps only the descriptors its map names, on every system. So concurrent captures wait on each other for nothing. Its takers only make and mark their own descriptors, and src/lib/process-command-test.f uses it twice as a place to pause. Acceptance: each taker shown to need no lock by what starts a program on Linux, macOS and Windows; no library takes it, the two cases pause another way, and the package goes or its header says what a program may still use it for. Depends: none. Claim: unassigned.
