---
title: "Keep host SQL from reading the compile's parameters"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:32:52.175815+01:00"
---

Problem: emit-parameter.f REFERENCE (:245-248) sums a $k's digits with no bound, and MARK-READ (:308) indexes map at k-1 under a signed test, so a host SQL $ followed by 19 or more digits wraps k and writes before the vector; a host $1..$n reads the compile's own parameters (emit-test.f:94-97: host SQL reaches the statement as written). Which host SQL fields a store accepts with a $ reference is not established. Acceptance: no host SQL text a store accepts holds a parameter reference (rejected when the store is read, with the field named), or a measured reason why one must; MARK-READ cannot index outside map for any accepted text; a test shows the rejection. Depends: none.
