---
title: "Re-enable hb's name stripping"
status: open
priority: 2
issue-type: task
created-at: "2026-11-07T07:59:56.932704+02:00"
blocks:
  - habu-move-engine-internal-fc2ba551
---

Problem: the hb a build writes keeps the name of every private engine word, so a program finds by name what a private section is meant to hide. With `require src/lib/string.f`, `: HELD ( -- n ) 0 ndict@ 0 ?do i XREF-REC XREF-NAME$ s" FACTS-DIE" STR:= if 1+ then loop ; HELD .` prints 1, for a word private to the engine package CHECK. src/habu/link-data.f BUILD-REC, (:341) writes each record with its name and src/habu/link-map.f NAMED (:224) marks every record of an engine named. The checker also finds a record's symbol through its name (src/core/check-walk.f REC-SYM :3910 answers 0 for an empty one; src/core/checker.f REC-HOME-SYM :21966), so a stripped record could not be judged in a checked call. Acceptance: the hb that `hb-build --engine` writes keeps no name on a record in a private wordlist and every public name, so HELD prints 0; symbol lookup does not go through the name; a baked definer that postpones a private word of its package still works (test/postpone-define.f); source-loaded tools and the linker run on it; hb.map keeps every name and marks the stripped ones; it builds an engine cold and warm to identical bytes; docs/architecture.md:95 says so; a test holds HELD. Depends: habu-move-engine-internal-fc2ba551. Claim: unassigned.
