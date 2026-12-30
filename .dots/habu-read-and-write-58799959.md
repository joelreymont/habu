---
title: Read and write JSON in pieces
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.798670+01:00"
---

Problem: JSON:PARSE needs the whole text and JSON:APPEND-STRING decodes a whole string; Ondo's 30 MB JSON line costs +29 to +59 MB (bob, /tmp/bob-habu-pieces-1230.md items 1-2); the writer fills only the caller's vector (census items 1-3). Acceptance: a JSON text of any size is read in pieces keeping only the members asked for; a decoded string can be cut at N bytes on a whole character, saying whether it was all; a writer drains to a sink. Depends: none. Claim: unassigned (design /tmp/jerry-bugs/design-jsonpieces-out.md).
