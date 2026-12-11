---
title: "Classify an OData type's kind in one place"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:00:29.312378+01:00"
---

Problem: src/lib/odata/metadata.f classifies one type name twice: KEY-REF-TYPE and its helpers for key refs, and VALUE-KIND and ENUM-VALUE-KIND for properties, so a key ref's kind and enum-type repeat its property's and the two can drift. Direction (review of 2bbc6f9c, L12): resolve property kinds before key refs, have KEY-REF-TYPE reject from the property's kind, and have key.f read the property's kind. Acceptance: one code path decides a type's kind; odata-test passes. Depends: none. Claim: unassigned.
