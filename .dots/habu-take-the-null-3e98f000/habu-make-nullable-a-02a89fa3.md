---
title: Make nullable a built-in family
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:35:56.686007+01:00"
---

Problem: nullable<a> is a library ENUM loaded at src/habu/boot-files.f:131, so the checker, rejection.f, sumtype.f, structure-decl.f, block-heap.f, include.f and the kernel cannot name it ("unknown type `nullable`"). Acceptance: the running checker registers nullable<a> (one cell, niche-null, none and some) as it does str; src/lib/adt/nullable.f holds NULLABLE:NONE and NULLABLE:SOME as CAST: words and loads after src/core/util.f; a nullable<u8> signature and a MATCH build in rejection.f, sumtype.f and block-heap.f through the chain; every existing user unchanged. Depends: none.
