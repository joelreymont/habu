---
title: Run CURL on a stock Windows host
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T01:23:25.906751+01:00"
---

Problem: a Habu program built for windows-x86-64 opens libcurl by the name libcurl-4.dll (src/lib/ffi-abi.f:696-711, VERSIONED-LIBRARY curl 4); test/compiler/windows-x86-64-build.f:175-181 checks only that name. On PULSAR-UA-106 (Windows, the SOLIDWORKS host) no libcurl*.dll exists on any PATH entry, so CURL:INIT fails with E-FFI-DLOPEN (Windows error 126) and every HTTP request of a Habu Windows program fails. Found 2026-12-19 by stuart's probe for SWAI's port, whose GanttPRO client and language provider must make HTTPS requests on Windows as the F# (.NET HttpClient) does. Acceptance: a Habu program built for windows-x86-64 that requires src/lib/net/curl.f completes an HTTPS transfer on a stock Windows host with nothing installed by hand, with TLS certificate checks as on Linux; how the library reaches the host is documented and tested. Depends: a design of how the library ships. Claim: agent=stuart.
