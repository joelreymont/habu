---
title: The file-objects suite entry takes 306 s alone
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T23:51:49.955177+01:00"
---

Problem: the suite entry file-objects (test/gate-stdlib-cases.f:198: test/file-objects.f and test/warm-engine.f) takes 306 s on spark run alone on master 43d51eb7 (bin/hb --load test/run.f -- file-objects; sampled CPU 146 s), and 464 s in the full suite; test/AGENTS.md gives the whole suite five minutes at most. warm-engine.f builds an engine cold and warm several times. Acceptance: the cause is named and removed; the entry, and the whole suite, finish within five minutes on spark. Depends: none.
