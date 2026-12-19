---
title: Match environment names without case on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:57:10.192121+01:00"
closed-at: "2026-12-19T23:20:12.507102+01:00"
---

Windows environment variable names ignore case, but process-command.f's PREPARE (:410), INHERIT-Z (:376) and UNSET? (:366) and process-env.f:188 match them exactly on Windows, so a child can get two entries for one variable (Path and PATH) and which it sees depends on order; ENV+'s 'explicit beats inherited' can then fail (found by the stuart-curlproxywin hunt, 2026-12-19, curl-test's UPPER-CHILD passing both no_proxy and NO_PROXY). Acceptance: on Windows a name matches its other-case spellings in every one of those words, as Windows' own lookup does (ordinal, case-insensitive), with a test on PULSAR that an explicit Path replaces an inherited PATH.
