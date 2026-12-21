---
title: Name the packages of src/core after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.491415+01:00"
---

Problem: 23 files in src/core define a package not named after the file, or none: src/core/arena-alloc.f src/core/arena.f src/core/call-window.f src/core/check-hook.f src/core/checker-owner-extension.f src/core/engine-error.f src/core/generated-declaration-dictionary.f src/core/internal-mark.f src/core/layout-buffer.f src/core/operand-rows.f src/core/path.f src/core/prefix-boundary.f src/core/sumtype-front.f src/core/sumtype.f src/core/top-row.f src/core/type-schema.f src/core/cell.f src/core/combinators.f src/core/enums.f src/core/exec-vector.f src/core/int-convert-retire.f src/core/sha256.f src/core/source-reset.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
