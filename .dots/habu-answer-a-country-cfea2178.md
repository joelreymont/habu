---
title: "Answer a country's alpha-2 code from its alpha-3"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T04:16:24.267417+01:00"
---

Problem: eForms notices write a buyer's country as an ISO 3166-1 alpha-3 code (cac:Country/cbc:IdentificationCode, e.g. FRA), while DATE:COUNTRY-ZONES (src/lib/date-zone.f) takes the alpha-2 code the tz database's zone.tab uses; Habu has no table from one to the other, so a consumer cannot get from what eForms writes to a country's zones. Acceptance: src/lib/country.f, package COUNTRY, holds the ISO 3166-1 officially assigned codes compiled in (generated once from iso-codes' json/iso_3166-1.json; no file read at run time) and one public word COUNTRY:ALPHA-3>ALPHA-2 ( str -- str ) answering a constant string, matched without regard to case, empty for a code the table lacks; src/lib/country-test.f (suite country) checks FRA -> FR, aut -> AT, GRC -> GR (not EL), ZZZ and the empty string -> empty, and that the table holds as many codes as the source file (249); a mutant dropping one entry fails that count. Depends: none.
