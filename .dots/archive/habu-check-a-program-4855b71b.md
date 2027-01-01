---
title: Check a program under the memory profiler
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T18:58:40.262418+01:00"
closed-at: "2027-01-01T21:45:59.202536+01:00"
---

Problem: hb --memory-profile FILE --check prog.f ends with 'hb: the memory profile cannot read /proc/self'. Likely the check's START closes the descriptors it inherited and the profiler's open /proc/self/statm is one of them; not confirmed. Acceptance: the command checks the program and writes the profile. Depends: none. Claim: unassigned.
