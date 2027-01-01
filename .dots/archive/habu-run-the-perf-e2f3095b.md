---
title: Run the perf tests where there is no CPU counter
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.635052+01:00"
closed-at: "2027-01-01T18:27:18.901116+01:00"
---

Problem: perf and xml-speed (src/lib/perf-test.f, src/lib/xml-speed-test.f) throw PERF:NO-PMU (-10274) on a machine without a CPU counter, such as pulsar under WSL, so its suite is never green and a real failure can hide among them. Acceptance: on such a machine the tests check what needs no counter, among it that PERF states there is none, and pass; on one with a counter nothing changes. Depends: none. Claim: unassigned.
