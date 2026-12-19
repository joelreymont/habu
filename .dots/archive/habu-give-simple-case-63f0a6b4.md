---
title: Give simple case folding its own package
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T23:49:05.668399+01:00"
closed-at: "2026-12-19T23:58:52.557964+01:00"
---

Problem: src/lib/unicode/simple-fold-data.f reopens package UNICODE-CASE-DATA, which src/lib/unicode/case-data.f opens, and src/lib/unicode.f requires only case-data.f. An engine that bakes unicode.f (a Windows control engine of the env-case lane did, its source now gone; master's hb and hb.exe do not) seals UNICODE-CASE-DATA with simple-fold-data.f outside it, so any --load source that requires src/lib/regex.f, src/lib/date.f or simple-fold-data.f itself stops with E-SEALED-PACKAGE at simple-fold-data.f's package line, rc 70, breaking the forth-card rule that the engine bakes every file of a package it bakes. A file that requires only unicode.f loads, as its require is a no-op on the baked file. Reproduced on PULSAR with that engine (/tmp/stuart-foldhunt/repro: fold-repro2.f and fold-repro3.f fail, fold-repro.f passes); master hb.exe and master and 3be37e5c Linux hb pass all three. The same file is still listed in test/one-package-test.f LISTED under the closed habu-name-the-pkgs-601209b2, with script-data.f and visible-data.f, whose requirers (script.f, visible.f) require them so a bake cannot split those. Acceptance: simple-fold-data.f defines UNICODE-SIMPLE-FOLD-DATA, emitted so by tools/unicode/case-generate.f; regex.f, date.f and tools/unicode/case-verify.f call SIMPLE-FOLD-MAPPINGS there; its LISTED line goes; a --load of a file requiring unicode.f and regex.f passes on an hb.exe that bakes unicode.f. Depends: none. Claim: unassigned.
