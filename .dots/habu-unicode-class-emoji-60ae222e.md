---
title: "UNICODE-CLASS:EMOJI?"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T19:28:22.935476+01:00"
---

Problem: Ondo must tell U+2764 (an emoji) from U+2192 (none); UNICODE-CLASS:SYMBOL? is true for both (bob). Name: Joel 2026-12-23 (interview, kaji session): "EMOJI? (Recommended)". Acceptance: UNICODE-CLASS:EMOJI? ( n -- bool ) answers Unicode's Emoji property from emoji-data.txt 16.0.0, pinned beside the other Unicode inputs; true for U+2764, the digits, # and *; false for U+2192. Depends: none. Claim: unassigned.
