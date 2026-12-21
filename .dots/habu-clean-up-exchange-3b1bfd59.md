---
title: "Clean up EXCHANGE's handle in a finally"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T07:06:00.990331+01:00"
---

Problem: change vltwrvosrurv (jb-performhalt, not landed) makes CURL:PERFORM serve a pending halt, and a halt unwind runs only finally blocks; BEARER EXCHANGE (src/lib/net/bearer.f ~1584) cleans its CURL handle in a catch, so a halted BEARER:TOKEN, IMDS or REFRESH request would leave its handle and connection open. Acceptance: before vltwrvosrurv lands, every CURL:PERFORM caller (rg the tree) releases its handle in a finally; a halted request leaves no handle open; the lane's curl-http, bearer and secret suites pass. Depends: none. Claim: unassigned.
