---
title: Write a JSON token back as JSON
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T13:59:29.033515+01:00"
closed-at: "2026-12-31T19:51:48.909160+01:00"
---

Problem: a program that keeps some members of a JSON text read in pieces cannot write them as JSON, since the comma rule is private to src/lib/json/copy.f. Acceptance: what it keeps of a text read in pieces becomes a JSON text of exactly those members. (A word that cut a held string at a length was dropped: a program that wants a string's first bytes reads the text with JSON:FEED and stops.) Depends: none. Claim: unassigned.
