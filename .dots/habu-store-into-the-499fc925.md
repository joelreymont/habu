---
title: Store into the name and row maps through one word
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:01:19.266847+01:00"
---

Problem: NMAP and ROWMAP (src/core/checker.f, since dd877730 and change ltrtluvxumup) keep the invariant that no cell at or above their high-water mark is non-zero by hand-written raises at each writer: SLOT>VAR, SIG-FORALL-DOMAIN (twice), type-family.f FRESH-LETTER (through an EXPORT of CHECK:NMAP-HW), RVAR-OF; a writer that forgets one lets a stale binding survive a reset unchecked. Acceptance: each map has one store word that encodes the value plus one and raises the mark, every writer uses it and the NMAP-HW export goes; the 9351 programs identical. Depends: none.
