---
title: Read a long XML comment or CDATA in pieces
status: open
priority: 3
issue-type: task
created-at: "2026-12-31T18:33:16.361254+01:00"
---

Problem: the XML reader holds a whole comment, processing instruction, CDATA section or tag in its window (src/lib/xml/state.f), so one of 6 MB costs 8 MB while a stream of small elements stays flat; Zen reads uploaded XML, Office and GAEB files through it. Acceptance: a comment, instruction or CDATA section ten times longer takes no more memory, given to the caller in parts or passed over; a tag stays whole; the same events for every other input. Depends: none. Claim: unassigned.
