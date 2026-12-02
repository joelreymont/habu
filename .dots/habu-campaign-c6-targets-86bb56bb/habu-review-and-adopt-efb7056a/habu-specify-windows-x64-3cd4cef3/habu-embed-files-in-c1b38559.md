---
title: Embed files in a cross-build
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.254561+01:00"
closed-at: "2026-12-02T19:04:10.258164+01:00"
---

Problem: EMBED:FILE runs at top level, so a cross-build runs it on the host, where its HEAP and FS calls are target words: Maki's linux-aarch64 to linux-x86-64 build stops with E-TARGET-WORD at src/lib/browser/app.f:39; niwa src/serve.f:70 likewise. Acceptance: a program embedding a file builds for linux-x86-64 and windows-x86-64 from an arm64 host and prints the file's bytes there. Depends: none. Claim: unassigned.
