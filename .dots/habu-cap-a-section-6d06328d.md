---
title: Cap a section by the solid, not its far walls
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:47:43.020858+02:00"
---

Problem: with a section on, src/lib/browser/viewport.js paints red every pixel whose front triangle faces away (fs, lines 415-417) and drops pixels past the plane by the pixel's centre (kept, line 413; 438 for picks), so red pixels show where nothing is cut. Seen on SwiftShader (2,708 for one box) and on an Apple M1 Max through Vulkan (4 to 192 a picture, once a dashed red line down a wall's edge). Three causes, each shown alone: a wall facing away ties in depth with the front wall along their shared edge; the cut is tested at the pixel's centre even where the triangle does not cover it; the facing sign from screen derivatives misfires on triangles nearly edge-on. Fixing the three in place leaves stray pixels at a real cut (realcard-report.md, Maki's tim/.out/lane; pages edge.html and the tries cure-*.js in /tmp/tim-van/realcard on weltbau). The usual way of CAD viewers: count the solid's far and near walls past the plane in the stencil, sample by sample, and paint the plane itself where the count is not 0, at its own depth. Acceptance: no red pixel where the plane cuts nothing, on both renderers, for 1 and 200 boxes from five sides; at a real cut the cap is the solid's outline to the pixel, for touching and nested solids too; picks agree with what is drawn; a picture with a section takes no longer than 1.5 times one without on 1,000 parts. No public word. Depends: none. Claim: unassigned.
