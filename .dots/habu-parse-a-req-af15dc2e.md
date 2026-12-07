---
title: Parse a request with loops, not recursion
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:24:40.892891+01:00"
---

Problem: src/lib/net/http-request.f TRIM-LEFT, TRIM-RIGHT, SIZE-TAIL? and HEX-SCAN recurse once per input byte, and a recursive call is never a jump, so a client picks the depth of the machine stack: a chunked POST whose size line is 8000 zeros ends a server on a 512 KiB stack with E-STACK-BOUNDS, and on an 8 MiB stack a head limit of about 128 KiB or more does. WINDOW-LINE also rescans a chunk-size line from its start on every read, so a line sent a byte at a time costs the square of its length. Acceptance: no client input sets the machine stack's depth in the HTTP server, a header of blanks and a chunk-size line of zeros past 200000 bytes are each answered under a raised HTTP:HEAD-CAP!, and a chunk-size line costs one scan. Depends: none. Claim: unassigned.
