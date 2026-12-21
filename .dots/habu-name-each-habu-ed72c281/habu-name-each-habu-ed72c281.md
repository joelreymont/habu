---
title: "Name each Habu source file's package after the file"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.005969+01:00"
---

Problem: Joel 2026-12-10 (via norbert; decided by the long-term rule the same night): a source file under src/ or tools/ defines exactly one package, named after the file's base name; 413 files define another-named package (217 of them share a package across their directory, SPARQL across 36 files) or none (72, most adding root words). Acceptance: each child's files follow the module rule (docs/forth.md "Packages"): a file defines one package named after it or, in a directory named after a package, reopens it and opens one part named after the file; a subject's files are parts of its package, named for sub-subjects, never operations; a package's public words a consumer calls keep their name where its face file keeps the package name (src/lib/sparql.f stays SPARQL), and any that must move go out in one install with every consumer fixed on its main first; files of root words get their package put in the default search order so no program changes; the suite passes before and after; entries leave the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
