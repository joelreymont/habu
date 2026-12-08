---
title: Check the core once in a macOS engine build
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:31:07.643958+01:00"
---

Problem: a macOS-target engine build checks src/core (checker.f, include.f, check-walk.f, rejection.f, type-family.f and the rest of the core) twice, while native, linux-x86-64 and windows-x86-64 builds check each file once: with HB_CENSUS=1 the macos-aarch64 build logged 8069 census lines for 4860 places, the native build 4953 for 4864 (/tmp/jerry-kai/census0/eng-*.err). The second check costs build time on every macOS build. Acceptance: the cause named with path:line; a macOS engine build checks each file as often as a native one, or the second check is shown to be needed and said where the build does it. Depends: none. Claim: unassigned.
