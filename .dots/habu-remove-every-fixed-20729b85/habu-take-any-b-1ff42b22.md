---
title: Take any B-spline degree
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.871189+01:00"
closed-at: "2026-12-22T20:25:21.051247+01:00"
---

Problem: src/lib/bspline.f:235 MAX-DEGREE 25 caps a degree and sizes per-task work buffers. Acceptance: any degree; work buffers sized from the degree, grown only when a larger one comes, with no allocation per evaluation; bspline tests pass, a degree above 25 included. Census: /tmp/jerry-bugs/caps-B.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-bspline
