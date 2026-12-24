---
title: Find why the paced chunked test fails under load
status: active
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.770416+01:00"
---

Problem: PACED-CHUNKED-CASE (src/lib/net/http-test.f:3355-3362) failed in 2 of ~21 http runs at load average 37-53 (answer not 200 with {"bytes":12}). Acceptance: the cause demonstrated and fixed at it; the case passes under forced CPU contention. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-pacedrca.
