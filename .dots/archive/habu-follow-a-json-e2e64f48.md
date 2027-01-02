---
title: "Follow a JSON pointer by a value's records"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T03:55:37.301467+01:00"
closed-at: "2027-01-02T10:05:27.276783+01:00"
---

Problem: JSON:AT (src/lib/json/value.f AT, POINTED, SEEK) on a value that JSON:INDEXED made scans the text before the place each time and answers a plain value, so every GET, FIND and EACH below it steps over the text again instead of using the records. Zen asks for places by pointer in some fifty words of the steps after reading; there its files' lists cost the square of their length until each caller is rewritten with GET. Acceptance: on an indexed value AT follows the pointer's names and numbers by the records and answers an indexed value, a plain value stays as it is, the same places and the same throws for every pointer (a drawn comparison), and a pointer into the last of n items costs about the same for 4n (instructions). Depends: none. Claim: agent=jarvis. Implementation ready: AT retains the indexed anchor, wide arrays use sparse checkpoints, and the 24-byte container records are unchanged. The matched native x86-64 CPU benchmark for 300 final-element lookups (1,000 / 4,000 / 16,000 items) is 103.7 / 419.8 / 1,669.5 ms before, 0.134 / 0.229 / 0.240 ms after, with exact results. Generated mixed and nested arrays, pointer semantics, convergence, json-value, json-schema, spec-cites and one-package pass. Cloud host has no CPU PMU; confirm instructions and Zen consumer suite on Spark before installation/closing.
