---
title: Make NAMED+ a note
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T10:36:53.172125+01:00"
---

Problem: src/core/compile-reads.f NAMED+ hands back its inputs like ENV+, and the file's header lists it among the words a program may skip, but src/habu/link-band.f NOTE-TABLE leaves it out (added by 48969a846eb0 after NOTE-TABLE was written), so a stripped link keeps its calls and links compile-reads.f into the program (path-fold lane, 2026-12-10). Acceptance: NAMED+ is in NOTE-TABLE, NOTES counts it, and a stripped program that reaches SOURCE-ROOT:NAMED holds no compile-reads.f word; link-place shows it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/named-note.
