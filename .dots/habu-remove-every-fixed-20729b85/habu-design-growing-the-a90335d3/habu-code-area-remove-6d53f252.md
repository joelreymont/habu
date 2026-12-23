---
title: "Code area: remove CODE-BAND:BYTES"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T10:55:27.930763+01:00"
closed-at: "2026-12-23T11:14:38.726319+01:00"
---

Problem: src/habu/layout.f:91-96 CODE-BAND:BYTES (REGION - DICT-SIZE, a build-time constant) has no caller in Habu or any consumer and turns wrong once the region is sized from the image; CODE:END CODE:START - answers it. Joel 2026-12-23 (interview): "Remove it (Recommended)". Acceptance: the word and package CODE-BAND are gone, listed in the next install notice. Depends: habu-code-area-add-bcd3508e. Claim: unassigned.
