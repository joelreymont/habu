---
title: Hold a picture sent to a model once
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:40:40.115141+01:00"
closed-at: "2026-12-31T19:36:16.529283+01:00"
---

Problem: MODEL:IMAGE+ (src/lib/net/model.f:2385) takes only finished base64 and the request copies it, so a picture is held three times while its request is made (carl /tmp/carl-jerry-1224.md item 5). Acceptance: a form that takes the bytes and encodes them into the request holds the picture once (its name approved by Joel before it lands); the peak bytes measured before and after. Depends: none. Claim: unassigned.
