---
title: Name the packages of src/lib/unicode after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.886680+01:00"
---

Problem: 11 files in src/lib/unicode open a directory-prefixed package (UNICODE-CASE-DATA), the fake namespace docs/forth.md "Packages" forbids: src/lib/unicode/case-data.f src/lib/unicode/class-data.f src/lib/unicode/class.f src/lib/unicode/collate-data.f src/lib/unicode/compose-data.f src/lib/unicode/decompose-data.f src/lib/unicode/decompose.f src/lib/unicode/line-break-test.f src/lib/unicode/line-break.f src/lib/unicode/simple-fold-data.f src/lib/unicode/table.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.

Approved (Joel 2026-12-23/24, interview): the files under src/lib/unicode/ become parts of package UNICODE
("Full UNICODE rename" over landing EMOJI? alone). The emoji data, its generator, verifier and test exist under the old
names in the unlanded change tpuyopuk.
Names: every public word of UNICODE-CLASS, UNICODE-CLASS-DATA, UNICODE-CASE-DATA, UNICODE-SIMPLE-FOLD-DATA, the
UNICODE-DECOMPOSE DT- constants, UNICODE-SCRIPT:SCRIPT and UNICODE-LINE-BREAK:ONE-LINE+ becomes UNICODE:<same tail>;
UNICODE:DECOMPOSITION, UNICODE:DECOMPOSITION-MAPPINGS, UNICODE:DECOMPOSITION-BYTES, UNICODE:COMPOSITION-KEY,
UNICODE:COMBINING-CLASSES, UNICODE:COMPOSITION-PAIRS; UNICODE:EMOJI? with its table the private part word EMOJI; the
collation tables stay in UNICODE ("Keep in UNICODE", not COLLATE). UNICODE-TABLE and UNICODE-VISIBLE keep their names
(hb carries them). Not yet approved: the collation tables' tails under UNICODE and the three renamed file paths
(decomposition.f, decomposition-data.f, composition-data.f).
