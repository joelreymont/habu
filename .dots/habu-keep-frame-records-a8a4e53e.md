---
title: Keep frame records on x86-64
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:06:25.286545+01:00"
---

Problem: once arm64 frames keep frame records and the profiler follows them (dot habu-profile-inclusive-counts-b1cf22ba), x86-64 frames still keep none (src/habu/t0-x64.f:213-221 only move rsp), so its profiler keeps the scan that charges returned words. Every x86-64 unit needs push rbp / mov rbp, rsp / pop rbp, since a body moves rsp (DIVIDE, RECIP-DIV); the walk reads the caller from [rsp] or [rsp+8] at the three instructions where the record is not current; rbp is the user area today, so a frame register costs a tier-0 register or a pinned base, chosen by measurement. Acceptance: on x86-64 a word's inclusive count holds only samples taken while it was live. Depends: habu-profile-inclusive-counts-b1cf22ba. Claim: unassigned.
