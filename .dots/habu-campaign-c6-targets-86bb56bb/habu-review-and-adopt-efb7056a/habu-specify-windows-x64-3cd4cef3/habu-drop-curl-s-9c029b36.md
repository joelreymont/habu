---
title: "Drop CURL's libc rows"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.221525+01:00"
closed-at: "2026-12-08T10:02:41.085218+01:00"
close-reason: done on master
---

Problem: src/lib/net/curl.f:270-283 and :644 call libc through PROCESS-SYMBOLS (open_memstream, fwrite, socket calls, fd_set walk), which Windows rejects, and curl.f sets no TLS trust option, so an OpenSSL-built libcurl on Windows lacks a CA bundle. Acceptance: curl.f calls no libc row on any target (bodies and headers through libcurl write callbacks into a vector, sockets through OS-SOCKET); on Windows each easy handle sets CURLSSLOPT_NATIVE_CA; Habu's curl tests pass on Linux and against a loopback server on pulsar. Depends: none. Claim: unassigned.
