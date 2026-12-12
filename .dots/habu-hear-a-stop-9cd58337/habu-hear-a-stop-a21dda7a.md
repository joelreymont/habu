---
title: "Hear a stop in CURL's waits"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-12T21:26:08.531407+01:00"
closed-at: "2026-12-15T10:40:05.174719+01:00"
---

Problem: per the adopted stop design, CURL's loop passes PROCESS:STOP-FD to curl_multi_poll while its latch is clear and wakes the main thread; CURL:NEXT-TAKE and CURL:AWAIT ask before each park and run PROCESS:STOP on the main thread, giving the transfer up before a throw; new public CURL:STOP-ASK. Acceptance: a child program that catches stops and waits on a CURL transfer to a listener that never answers ends of SIGTERM within a second; one that sets no STOP-FD still waits; a hook that throws leaves the transfer given up. PROCESS:STOP's doc (src/lib/process.f) gains its contract: the code a STOP throws is never one a caller retries (MODEL's RESENDS? class, SCRAPE's backoff), so a stop stops every retrying caller; the stop spec assumes it (spec/CurlStop.tla, ModelCall.tla AwaitStop). Depends: habu-wake-libcurl-at-a48d4eac (same poll words), habu-model-the-curl-199adb7e for landing (TLC). Claim: agent=stuart workspace=.jj-ws.noindex/curl-stop
