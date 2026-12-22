---
title: "Remove the test runner's name and nesting caps"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.777738+01:00"
closed-at: "2026-12-22T20:31:46.522882+01:00"
---

Problem: src/lib/test/suite.f:16 NAME-CAP 128; src/lib/test/runner.f:28 GT-FAIL-NAME-CAP 128, :158 GT-CAP-NEST-MAX 8, :31 GT-NAME-MAX 64. Acceptance: none remains; the runner holds any name and nesting; the suite passes. Census: /tmp/jerry-bugs/caps-B.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-runner
