---
title: "Reject a parses: count a body's straight-line reads contradict"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:10:52.834137+01:00"
---

Problem: the parses: check bounds a body's reads only as none, at most one, or more than one, so with ': W ( -- ) parse-name drop parse-name drop ;' and 'parses: W 11', tools/check.f --verify-only gives 0 where --load gives 70 (E-MISMATCH at the next definition). Acceptance: a parses: count that differs from a count the body reads on every path (two or more reads with no branch or loop between them) is rejected at the declaration, with the same status under --verify-only, hb --check and hb --load. Depends: none. Claim: unassigned.
