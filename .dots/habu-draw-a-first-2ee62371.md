---
title: "Draw a first picture whole on Mesa's Apple driver"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:47:43.049819+02:00"
---

Problem: on Linux on Apple silicon (Mesa 26.3 devel, its Vulkan driver for the M1) a view's first picture of a made design comes out with a magenta ground, 502,377 pixels, until the next draw, and again when a later picture grows tenfold: a single pass of 1,700 triangles at 4 samples shows it, 1,200 do not, and storeOp store in place of discard (src/lib/browser/viewport.js:1619) takes it away. Inferred: the driver outgrows its triangle memory and starts the pass again from a colour it was told to discard. Pages: first.html in /tmp/tim-van/realcard on weltbau. Acceptance: the first picture is right there; what storing the samples costs is measured on that card and on one other, and it is stored only where it is needed if it costs. Depends: none. Claim: unassigned.
