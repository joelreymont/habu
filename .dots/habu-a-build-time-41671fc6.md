---
title: A build-time read past its extent links a stale object
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T18:52:55.057744+02:00"
---

Problem: a build-time run that steps a pointer out of its variable reads a cell the linker does not see, so a warm build keeps a stale value. p.f: `package XEXT public variable XA variable XB 5 XB ! : XB-VIA-XA ( -- n ) XA 2 cells + @ ; ;package`; q.f: `require p.f  XEXT:XB-VIA-XA constant SEEN`; main.f: `require q.f  : MAIN ( -- ) SEEN . ;`. After 5 is edited to 6, the warm build prints 5 and a cold one 6. The linker takes a run to read only the extents its addresses name; docs/forth-card.md:465-467 states the gap. Decision: the checker rejects the dereference of a stepped pointer; the linker does not change. Acceptance: this program, and the same read from one file's last cell into the next file's first, are rejected, or their warm build equals the cold one, each a case of test/file-objects.f; the card's lines are deleted. Depends: habu-refuse-an-unbounded-05e30f47. Claim: unassigned.
