---
title: Cast the same shadow twice
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:47:43.076107+02:00"
---

Problem: the same view of 200 parts drawn twice on an Apple M1 Max through Vulkan differs in 48,416 pixels, by up to 57 of 255, all in shadows, once with a visibly paler one; SwiftShader draws it the same each time (realcard-report.md, point 4, Maki's tim/.out/lane). Cause not known: a shadow map read before it is whole, a pass's order the driver does not keep, or samples taken at random. Acceptance: the cause named; two draws of one view agree in every pixel, or the difference is shown to be the driver's rounding and below what an eye sees. Depends: none. Claim: unassigned.
