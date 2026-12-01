---
title: Stream a raw deflate into a vector
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T12:45:16.977657+01:00"
---

Problem: ZLIB has only a one-shot deflate (src/lib/zlib.f DEFLATE-RAW), so Maki's TRIM:PACKED builds its whole reordered packet in scratch before deflating it: 187,471,664 bytes on the van's largest packet (tim, /home/joel/.local/state/herdr-core/default/files/t16/tim-habu-deflate-2026-12-01.md). Acceptance: a raw deflate stream that appends to the caller's VEC:vector<u8> takes its source in any number of pieces, and its bytes equal DEFLATE-RAW's of the joined source. Depends: none. Claim: unassigned.
