---
title: Date linear and family memos across a store swap
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T10:01:32.220625+01:00"
---

Problem: STORES-OPEN and STORES-CLOSE (src/core/checker.f near :16024, :16034) swap USIGS without moving TFM-EPOCH, so the scratch linear memo LM (near :16112) keeps entries a build made at content offsets the host then reads for its own contents (LM-EXACT checks only UEND, near :17857; E-LIN-EXPLICIT? near :19584 reads LM@ with no store check). Path: LINKER:WITH (src/habu/linker.f near :5172, :5962) opens and closes the build's stores; the host's next top-level line reads a build entry, so CHECKER-STEP-RUN's exp flag (near :11141) can skip a linear rejection or raise a spurious one. Reached inside one process by test/fixtures/file-objects/build.f; REACH (src/core/type-family.f near :2116) and MEMBERS (near :4619) are dated by the same epoch and keyed by ids a swap reuses. Acceptance: no memo dated by TFM-EPOCH answers across a store swap; a test that fails on master and passes after; every verdict and message unchanged on the 9351 programs; warm equals cold; the nine suites and file-objects pass. Depends: none.
