---
title: Write nested GRAPHs of different variables linearly
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.239211+01:00"
---

Problem: GRAPH ?a { GRAPH ?b { ... } } nested 3, 4 and 5 deep wrote 2231, 4289 and 8403 bytes (one arm per graph combination; 2454, 5108 and 11074 after qmstnlpo), so the statement doubles per level. Acceptance: a nest of GRAPHs of n different variables writes a statement linear in n; answers unchanged. Depends: 16e24bf8.
