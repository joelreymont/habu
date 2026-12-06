---
title: Point the reads rejection at the construct
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:50:08.041844+01:00"
---

Problem: the 512-reads rejection (MOST, src/lib/sparql/syntax.f:56; CHECK-READS src/lib/sparql/emit-binding.f:54-62) reports 'found the end of the query' rather than the construct whose reads crossed the bound, so its reader cannot tell what to shorten. Acceptance: the rejection names the place, source line and construct that crossed MOST, Rust-style, with a test in emit-test.f. Depends: none. Claim: unassigned.
