---
title: Link zero buffers without writing their bytes
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T15:28:18.636986+01:00"
---

Problem: a program holding `$80000010 BUFFER: Z` builds for windows-x86-64 in 26.9 s at 10.5 GB RSS, so the link materializes zero data byte by byte. Acceptance: a build's time and memory do not grow with the size of a zero BUFFER:, on every target. Depends: none. Claim: unassigned.
