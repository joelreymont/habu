---
title: "Type STR:ASCII-UPPER and ASCII-LOWER on bytes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T08:03:01.794782+01:00"
---

Problem: src/lib/string.f ASCII-LOWER and ASCII-UPPER are `( n -- n )`, so a caller that stores the result with `c!` or into a u8 local needs a conversion (Tender: tenderd/bidding.f:1441, classify.f:1259, 1416, 1417, node.f:1243, platforms/deutsche-evergabe.f:187). Acceptance: both are `( u8 -- u8 )`; Habu's callers check; Tender's six sites type their locals u8 with no conversion. Depends: none. Claim: unassigned.
