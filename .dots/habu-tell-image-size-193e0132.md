---
title: Tell image-size a map from another image by its hash
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.989939+01:00"
---

Problem: tools/image-size-lib.f MEASURE reads the map beside the image and relies on CODE-ATTR's tiling (tools/image-names.f:171-173, a map from another image attributes nothing unless its rows tile the code) to notice a stale map, though the map's second line now names its image by SHA-256. Acceptance: image-size given an image whose map names another image ends with a message saying so, and the tiling guess is no longer what catches it; a test holds it. Depends: none. Claim: unassigned.
