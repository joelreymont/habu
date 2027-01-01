---
title: Shrink a mapped block at the mapping limit
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.553749+01:00"
closed-at: "2027-01-01T19:49:27.545043+01:00"
---

Problem: REMAP (src/core/block-heap.f:784) throws E-MEM-MAP when mremap refuses, which a shrink can meet: at the process's mapping limit (vm.max_map_count) a shrink that splits a mapping is refused though it asks for no memory. A caller that gives memory back then fails. Acceptance: a shrink never throws; where mremap refuses one, the block stays where it is and its tail pages go back (DROP-PAGES), as UNMAP does; a test at the limit shows it. Depends: none. Claim: unassigned.
