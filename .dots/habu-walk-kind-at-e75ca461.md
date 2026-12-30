---
title: "Walk KIND-AT's extents on the stack"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.848499+01:00"
---

Problem: KIND-AT (src/lib/db.f:735) walks a map's extents in locals; with the walk on the stack a GET runs 48 fewer instructions (1,091.0 to 1,042.9 with one extent, 1,130.8 to 1,082.8 with six; variant e in /tmp/jerry-bugs/maponce, design-maponce-out.md). Acceptance: GET's instructions:u per call at least 4% lower, replies byte-equal, lean-habu's KIND-AT pin re-pinned. Depends: none. Claim: unassigned.
