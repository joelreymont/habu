---
title: Make the linux-x86-64 libcurl bundle for cross-builds and pulsar
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T09:52:01.997627+01:00"
---

Problem: since 2048fa76 an engine opens libcurl from beside the program, placed by hb-build from ~/.local/opt/habu-bundle/<target>; spark and pulsar have no linux-x86-64 bundle (spark has linux-aarch64 and windows-x86-64), so an x86-64 cross-build places nothing and 16 suites fail E-FFI-DLOPEN on pulsar (mcp, curl-http, http, model, ...; batch 49, 2026-12-20). Acceptance: ~/.local/opt/habu-bundle/linux-x86-64/{libcurl.so.4,LICENSES/COPYING} built per docs/bootstrap.md Requirements (upstream curl 8.24.0, source SHA-256 and signature checked, built on an x86-64 host) on spark (for cross-builds) and pulsar; an x86-64 cross-build places it and the x86-64 suite on pulsar shows only the baseline's set-aside red (signature-nesting). Depends: none. Claim: agent=jerry workspace=none (host setup).
