---
title: Assert state, not wall time, in http-test, httpc-test and curl-test
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T14:29:59.969495+01:00"
closed-at: "2026-12-07T14:41:52.913881+01:00"
---

Problem: the census /tmp/jerry-kai/walltime-census.md lists assertions in http-test, httpc-test and curl-test that fail when elapsed wall time passes a bound; a loaded host fails them without a defect. Acceptance: each listed assertion asserts what the case means to show from state the test can read, or thread CPU time for a cost bound, never an upper bound on wall time; any sleep used to wait for a state polls the state instead; the file passes with its process stopped for seconds mid-case. Depends: none. Claim: unassigned.
