---
title: Cut a decoded JSON string at a length
status: open
priority: 2
issue-type: task
blocks:
  - habu-read-and-write-58799959
created-at: "2026-12-31T13:59:29.033515+01:00"
---

Problem: JSON:APPEND-STRING decodes a whole string: Ondo shows 4000 bytes of a tool's output and decodes all of it, 22 to 85 ms and +29 MB for 30 MB; and a program that keeps some members of a JSON text read in pieces cannot write them as JSON, since the comma rule is private to src/lib/json/copy.f. Acceptance: a program appends at most N bytes of a string's decoded text, on a whole character, and learns whether that was all, at a cost that follows N; what it keeps of a text read in pieces becomes a JSON text of exactly those members. Depends: habu-read-and-write-58799959. Claim: unassigned.
