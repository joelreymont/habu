---
title: "Pass a check run's standard output through uncapped"
status: closed
priority: 3
issue-type: task
created-at: "2026-10-02T13:49:03.883215+02:00"
closed-at: "2027-01-01T21:18:04.664275+01:00"
---

Problem (lane 319 r4-chkout, 9ef2f891): check.f captures the run's stdout into CHK-OUT-CAP (32 KiB) only to replay it, so a checked program that prints more is rejected (rc 70) though it is valid; stderr must stay captured (check.f rewrites the subject's name in it and filters it for JSON). Acceptance: src/lib/process.f gains a capture that captures stderr only and lets stdout through to check.f's own stdout in order; check.f uses it; a fixture printing 1 MB checks rc 0 with all its output; the stderr cap rejection stays. Files: src/lib/process.f, tools/check-core.f.

Review 331 (of 9ef2f891): keep CHK-RUN-CAPPED; CHK-RUN-TOO-BIG drops its stdout clause ("the run wrote past its capture of 131072 bytes of standard error"). check.f already replays stdout before stderr (CHK-HANDLE-HB), so no reorder; a stderr-cap or deadline rejection would then follow partial live stdout instead of empty stdout: own that with a test. Shared library change: the full native suite applies.
