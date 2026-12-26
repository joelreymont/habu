---
title: Find why the paced chunked test fails under load
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.770416+01:00"
closed-at: "2026-12-26T16:19:16.507166+01:00"
---

Problem: PACED-CHUNKED-CASE (src/lib/net/http-test.f:3355-3362) failed in 2 of ~21 http runs at load average 37-53 (answered 408). Cause: a body piece reached the socket before the body deadline but the server task got CPU only after it, so AIO answered its wait timed out (src/lib/aio.f LAPSED?, by its rule a deadline inside the kernel wait wins), and WAIT-FILL (src/lib/net/http-request.f) answered late at once on a false wait past the deadline, never taking the bytes then queued as the late budget the file's header promises. Acceptance: the cause demonstrated and fixed at it; the case passes under forced CPU contention. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-pacedrca.
