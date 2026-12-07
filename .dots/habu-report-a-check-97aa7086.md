---
title: "Judge a retired or computed loader call as the load does"
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T21:49:48.939671+01:00"
---

Problem: tools/check.f gives its own E-LOADER-FORM (src/habu/verify-source.f:882-907) where the load gives another record or none. One form a line:

- `undefine include`, `: include ( -- ) ; immediate`, `: X ( -- ) include ;`: loads, rc 0; check.f and --verify-only are E-LOADER-FORM at `include` in X.
- `undefine require`, `: require ( -- ) parse-name drop ;`, `require x.f`, `1 .`: loads and prints 1; check.f and --verify-only are E-LOADER-FORM at 3:1, "loader word used after the file defined its name".
- `undefine require`, `require x.f`: the load is E-UNDEFINED at `require` 2:1; check.f is E-LOADER-FORM there.
- `s" x.f" 2 drop required`: the load is E-MISSING-SOURCE at `required`; check.f is E-LOADER-FORM, "dynamic (non-literal) loader path".

Acceptance: check.f, plain and --verify-only, gives the load's first record for each program, and none where the load gives none; a test pins them.

Depends: habu-report-every-record-85422112. Claim: unassigned.
