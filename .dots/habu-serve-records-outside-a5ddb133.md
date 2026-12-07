---
title: Serve records outside a region from spare blocks
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T06:51:31.794678+01:00"
---

Problem: src/lib/sparql/region.f puts an ended region's blocks on the plan's spare list, which only a region reads; the plan's own records (src/lib/sparql/emit.f EMIT, through its `al`) and an outermost OPTIONAL's copied fields (src/lib/sparql/emit-item.f COPY-OPTIONAL) are made outside every region and come from the syntax arena, so spare blocks sit idle while the arena maps more. Acceptance: those records reuse a spare block when one is idle; no heavy family's peak rises; opt-nested-bind's and exists-optional-filter's peaks fall; every emit-test compile's SQL unchanged. Depends: none. Claim: unassigned.
