---
title: "Size HTTP's request id buffer for the id it holds"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:50:19.887024+01:00"
closed-at: "2026-12-22T19:50:27.292596+01:00"
---

Problem (cap census, 2026-12-22): src/lib/net/http-arena.f:60 ID-CAP is 32 bytes, but MAKE-ID (src/lib/net/http-response.f:72-80) writes r, the connection number, - and the request's sequence number, up to 40 bytes, unchecked (ID+, ID+C), past ID-BUF into NUM-BUF. Acceptance: ID-CAP holds the longest id MAKE-ID writes, derived from what it holds. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-idcap
