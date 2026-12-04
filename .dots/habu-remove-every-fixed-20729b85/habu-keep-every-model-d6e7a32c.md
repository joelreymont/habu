---
title: Keep every MODEL rate-limit window
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.144190+01:00"
closed-at: "2026-12-04T20:59:44.037165+01:00"
---

Problem: src/lib/net/model.f keeps 64 windows (WINDOWS) and evicts the stalest, losing its learned limits and, with sends out, its OUT count. Acceptance: windows are a list never freed, a charge points at its window; a test with more than 64 keys keeps the first key's limit; ModelCall's charged invariants pass TLC. Depends: none. Claim: unassigned.
