---
title: "Use PROP:CHECK where a property beats cases"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.315263+01:00"
blocks:
  - habu-reduce-failing-prop-1fce9b1c
---

Goal: Joel 2026-12-01: "review other tests we have to make sure we are using prop testing where we benefit from it". Three audits of src/lib and test/ (2026-12-01) found tests whose behaviour has a cheap oracle but only hand-picked cases; each child is one area. Acceptance per child: each named test checks its property under PROP:CHECK at a fixed seed, fails on a one-edit mutant of the code it covers that today's cases miss, and the suite stays within its time. Depends: habu-reduce-failing-prop-1fce9b1c.
