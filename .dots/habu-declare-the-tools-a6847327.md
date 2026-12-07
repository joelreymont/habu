---
title: Declare tool storage needed by pointer rules
status: open
priority: 3
issue-type: task
created-at: "2026-09-18T10:24:05.100828+03:00"
---

Problem: two tools read a pointer out of a cell that is not declared to hold one, through `ptr-field` on a base whose pointee is not a pointer: tools/lint/text.f:26 (LINT-SLAB:BUF-FIELD, `( ^n -- ^^u8 ) 0 ptr-field`, over a slab of three caller-owned cells: backing pointer, capacity and length) and tools/check-core.f:108 (CHK-PTR-U8-FIELD, `( ^a -- ^^u8 ) 0 ptr-field`). habu-refuse-ptr-field-331a9731 rejects that shape, so both tools would stop loading when its rejection lands. Acceptance: each site reads through a declared pointer cell (PTR-VARIABLE, `TYPED-VARIABLE NAME ^t`), a declared record's generated accessor, or a private `CAST:` in the package that owns the storage, with its bounds checks, published sizes and behaviour unchanged; the lint and check tests pass; no other tool has a `ptr-field` or `byte-view` the designed rules reject. A pointer and length pair the rules admit stays as it is. Depends: none. Claim: unassigned.
