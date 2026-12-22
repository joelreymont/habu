---
title: Extract the decoders of untrusted bytes
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:23:00.210247+01:00"
---

Problem: JSON (src/lib/json*, 7.4k lines), the protocol parsers in src/lib/net and inflate read untrusted input with hand-written code. Acceptance: each decoder extracted with memory safety and round-trip (encode then decode is identity) proved, no slower. Depends: the verified extractor. Claim: unassigned.
