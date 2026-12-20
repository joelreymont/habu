---
title: Run the pinned libcurl on Linux and Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:18:54.591448+01:00"
---

Linux and Windows now open the pinned libcurl 8.24.0 beside the program (docs/bootstrap.md, Requirements and Bundle directory): hb-build places it from the bundle directory, curl.f throws E-CURL-VERSION for another version, its rules and curl-test target 8.24 and the workarounds older releases needed are gone, and curl-test passes on Linux and on PULSAR. What remains:

- macOS keeps its system libcurl (Joel via Jarvis, 2026-12-20: "Keep macOS supported. Make the new packaged dependency Linux-only and preserve the existing macOS loader and behavior, including existing guards. Do not land an untested macOS break or change shared behavior that needs macOS qualification."); its pin is the dot "Pin libcurl on macOS" (habu-pin-libcurl-on-18bb299b), blocked until a Mac is available.
- Consumers place libcurl beside their Linux and Windows images before the Habu install that carries this change: Tender, Zen and every other owner of a program that requires src/lib/net/curl.f, and SWAI's dotnet-proxy, whose libcurl behaviour is re-derived on 8.24.

Acceptance: every Linux and Windows consumer image ships the pinned libcurl and its licence texts, and then Habu installs the change.
