---
title: Read a CONNECT status and a set body in CURL
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T23:21:31.582662+01:00"
closed-at: "2026-12-19T23:24:41.184239+01:00"
close-reason: "CURL:CONNECT-STATUS and CURL:BODY? added in src/lib/net/curl.f; curl-test.f covers 407, 502, a closed CONNECT and a direct request, and BODY? on a new handle, after BODY!, an empty BODY! (sent as POST, Content-Length: 0), RESET, GET! and an empty BORROW-BODY!."
---

SWAI's DOTNET-PROXY:PERFORM retries as .NET's handler does and needs two CURL readers: CURL:CONNECT-STATUS ( handle -- n ), CURLINFO_HTTP_CONNECTCODE of an idle handle's last transfer, 0 when no CONNECT answered; CURL:BODY? ( handle -- bool ), true once BODY! or BORROW-BODY! set a body, an empty one included (.NET's request.Content non-null), until RESET or GET!. Tests in curl-test.f: 407, 502, clean close and direct for CONNECT-STATUS; new, set, empty, RESET and GET! for BODY?.
