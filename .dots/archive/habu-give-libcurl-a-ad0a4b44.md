---
title: "Give libcurl a body's length in 64 bits"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T08:13:05.964098+01:00"
closed-at: "2027-01-01T08:13:14.873383+01:00"
---

Problem: src/lib/net/curl.f's BODY-LEN! gave a request body's length with CURLOPT_POSTFIELDSIZE, a C long, which is 32 bits on Windows: a body of 2 GiB or more got a wrong length there. Acceptance: the length goes through CURLOPT_POSTFIELDSIZE_LARGE, a curl_off_t on every target. Depends: none. Claim: unassigned.
