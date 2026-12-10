---
title: Give warm-engine its own suite
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T17:29:37.757926+01:00"
---

Problem: test/gate-stdlib-cases.f puts test/warm-engine.f in the file-objects SUITE entry, so its five engine builds run in series after file-objects on the run's critical path (192 s of a 194 s run at 7b69e3b4); the two share no setup. Acceptance: warm-engine.f is a SUITE entry of its own; the full run's wall time drops by its share. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/warm-own.
