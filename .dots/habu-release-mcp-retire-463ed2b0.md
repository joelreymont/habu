---
title: "Release MCP RETIRE's CURL handle on every exit"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T22:33:23.785627+01:00"
---

Problem: RETIRE (src/lib/net/mcp.f ~2333) takes the handle out of the entry, cancels, then runs DRAIN's CURL:NEXT (~2340); after a BUF:ENSURE or BUF+ throw in TRANSFER mid-flight, a halt arriving after the last NEXT-TAKE is served in DRAIN's NEXT-TAKE and the unwind passes h CURL:CLEANUP (~2343), and no later RETIRE finds the handle: a leak (norbert, TLC decision spark:/tmp/norbert-tlc-modeltake-decision.md F7, pre-existing). Fix (norbert): [: idx h DRAIN ;] [: h CURL:CLEANUP ;] finally. Acceptance: the handle is cleaned up on every exit of RETIRE; a test or the spec shows it; its own commit. Depends: habu-book-a-fully-8d5c32ad (same file, land after). Claim: unassigned.
