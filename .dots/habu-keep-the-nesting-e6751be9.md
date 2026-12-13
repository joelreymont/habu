---
title: Keep the nesting cost test true under host load
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T04:16:57.553548+01:00"
---

Problem: test/signature-nesting.f's TWINS bound ('checks 64 levels within 6 times 16', a ratio of thread CPU times) failed once while an 8-way corpus run kept the host about 99% busy, and passed alone 3/3 on master and candidate (/tmp/jb-rnum). A CPU-time ratio moves with cache and memory contention, so the test can fail without a regression. Acceptance: the cause shown (what moves the ratio under load); the test measures growth by something load cannot move (a deterministic count of work the checker does, or instructions where the host gives them) without adding a runtime check to the engine, or by a margin shown to hold under the suite's own full parallel load; it still fails on an engine whose nesting cost is quadratic (show it on master before 'Let copies of one source pair without making'); 20 runs under a full suite's load pass. Depends: none.
