---
title: "Bound HTTPC's name lookup by its deadline"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T14:22:30.915628+01:00"
---

Problem: HTTPC:SEND's RESOLVE calls getaddrinfo (src/lib/net/httpc.f:561), which blocks for the system resolver's own timeout, against the contract at httpc.f:6-7 (every wait bounded by DEADLINES!): a 2000 ms deadline returned after 10029 ms (jorge, reproducer spark:/tmp/jorge-httpc-resolve/README.md, runs on neubau). Acceptance: a SEND whose lookup outlasts its deadline returns within it, reporting timeout at NEXT; the lookup's resources are given back; any task coordination has a TLA+ spec (AGENTS.md); the reproducer passes. Depends: none. Claim: jerry, design lane.
