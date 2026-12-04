---
title: Decode base64 in one pass
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T01:10:31.944969+01:00"
---

Problem: BASE64:DECODE-URL (src/lib/base64.f:271) converts each character twice through TABLE-SEXTET's range compares (:45-53), once in URL-CHECKED :158 and again in URL-BITS :172; DECODE and DECODE-URL+ likewise. A bearer token's three segments take 11.6 us of a 52.7 us check. Acceptance: each character's six bits come from one table read per pass, the whole input still checked before writing; decodes and rejections unchanged; a token's three segments in under a third of today's time. Depends: none. Claim: unassigned.
