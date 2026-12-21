---
title: Name the packages of tools after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.186381+01:00"
---

Problem: 44 files in tools define a package not named after the file, or none: tools/chain-run-build.f tools/check-all-errors-core.f tools/check-core.f tools/check-verify-child.f tools/check-verify-core.f tools/code-dump-arm.f tools/code-dump-core.f tools/code-dump-x64.f tools/code-owner-main.f tools/com-bind-lib.f tools/hb-build-lib.f tools/hb-build-report.f tools/hb-cli-contracts-test.f tools/hb-open-failure-test.f tools/image-size-lib.f tools/imagedisasm.f tools/imgdump.f tools/lsp-core.f tools/lsp-source-index.f tools/lsp-test-lib.f tools/lsp.f tools/perf-map-core.f tools/source-discovery-test.f tools/source-discovery.f tools/test-issuer.f tools/tier0-profile.f tools/xref-test-fixture.f tools/zed-run-lib.f tools/zed-run.f tools/asm-src-test.f tools/check.f tools/code-dump.f tools/com-bind.f tools/engine-size.f tools/gate-json-assert-core.f tools/hb-build.f tools/imagedisasm-test.f tools/json-only-core.f tools/lsp-test.f tools/perf-map.f tools/seed-main.f tools/seed.f tools/sha256-file-test.f tools/stdlib-date-test.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
