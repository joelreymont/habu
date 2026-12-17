---
title: Keep float cell facts at a call-free loop head
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:22:36.860533+01:00"
---

Problem: HEAD-FACTS (src/habu/t0.f near :1726) keeps only integer facts (`INT-MASK and`), so a float local read in a loop that calls nothing reloads from its slot every turn (Maki: LERP's al/be in bspline.f, SCALE's b in predicates.f; found by tim's float-call design). Acceptance: a leaf loop's head keeps the float cells its tokens read, restoring them at back edges as integer ones are; arm64 first with x86-64 and Wasm byte-identical; Maki's kernels bit-identical; the 9351 programs identical. Depends: none.
