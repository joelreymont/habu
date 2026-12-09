---
title: "End a cast's walk over a family that grows its argument"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:36:55.941946+01:00"
---

Problem: `package GRP STRUCTURE grow<a> FIELD hd a FIELD tl ^grow<^a> ;STRUCTURE private CAST: >G ( ^u8 -- ^grow<n> ) ;package` dies with `checker: term walk too deep (cyclic term)`, rc 89: CAST-INTRO* and CAST-MAY-LINEAR* (src/core/checker.f) key their seen set on the family and its argument terms, and grow<^a>'s members are built over a new ^a term per instance, so the key never repeats; the cast walk's header comment says a recursive member names the same terms. Acceptance: the program gets the load's answer with no internal error, for any family whose recursion changes its argument, self or mutual. Depends: none. Claim: unassigned.
