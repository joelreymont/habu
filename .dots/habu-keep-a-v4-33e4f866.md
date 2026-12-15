---
title: Keep a V4 annotation that has no value
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:17:41.096943+01:00"
---

Problem: ANNOTATION-START (src/lib/odata/metadata.f near :1116-1124) keeps an <Annotation> only when it carries a value attribute, so SAP's valueless V4 terms in out-of-line <Annotations> blocks (<Annotation Term="SAP__core.Computed"/>, Core.Immutable; a valueless Boolean term means true) are lost: sapd's 23 V4 fixtures hold 1,195 Computed and 69 Immutable marks, all dropped, while a valued Common.Label in the same block is kept (mark, spark:/tmp/mark-habu-v4core/v4core.md, reproducer /tmp/mark-habu-v4core/probe/probe.f). Acceptance: a valueless Annotation is kept with empty text, as a valueless OptionalParameter is, so ANNOTATION-OF finds it; mark's probe prints Computed and Immutable present for QualityTaskInternalId and QualityTaskOrigin; a test in the odata suite fails on master; the odata suite and file-objects pass. Depends: none.
