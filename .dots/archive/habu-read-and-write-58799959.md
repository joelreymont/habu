---
title: Read JSON in pieces
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.798670+01:00"
closed-at: "2026-12-31T14:15:38.046805+01:00"
---

Problem: JSON:PARSE needs the whole text, so a program that reads JSON from a file or a socket holds all of it: Ondo's 30 MB JSON line costs +29 to +59 MB, and Zen reads a JSON file whole to walk it (src/document/json.f). Acceptance: a program gives a JSON text of any size in pieces cut anywhere and gets each name, scalar, string part, open and close in order, able to pass a member over; the text is checked as PARSE checks it, a repeated member name aside, with the same place in a rejection; memory follows the longest name or number, not the text; drawn texts and cuts show it equal to PARSE and WALK; PARSE and the writer cost what they did. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-jsonfeed.
