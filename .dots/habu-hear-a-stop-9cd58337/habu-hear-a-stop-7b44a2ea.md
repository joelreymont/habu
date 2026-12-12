---
title: Hear a stop while a model call rests
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T21:26:08.544312+01:00"
---

Problem: per the adopted stop design, MODEL's REST-PARK asks CURL:STOP-ASK before its park, and MODEL:AWAIT cancels a resting or held call when the hook throws, lets it land E-CANCELLED and idle, then rethrows. Acceptance: a child that catches stops, waiting on a model call resting on a long Retry-After, ends of SIGTERM within a second; with a hook that throws, the call is idle and the code rethrown through MODEL:CHAT and AGENT:RUN. Depends: habu-model-the-curl-199adb7e for landing (its ModelCall TLC runs). Claim: agent=stuart workspace=.jj-ws.noindex/model-stop
