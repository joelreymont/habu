---
title: Keep a frame record in every calling primitive
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:45:46.161727+01:00"
---

Problem: FPRIM-L (src/habu/habu1.f:108-114) registers a primitive whose body must push a frame record around each call it makes, but Linux arm64's OS-TIMER-NOW (src/os/linux-aarch64/sys.f:141-156, mono-ns, registered FPRIM-L at habu1.f:4084) saves x30 in a plain slot and calls clock_gettime with no record, so a walk of the frame-record chain skips mono-ns's caller (test/gate-debug-lib.f GDB-PROFILER-CLOCK-CALLER fails under the arm64 chain walk of dot habu-name-the-callers-06420c42). Other FPRIM-L bodies that call may break it too. Acceptance: every primitive registered FPRIM-L on arm64 either makes no call or keeps a frame record around each; GDB-PROFILER-CLOCK-CALLER passes under the chain walk. Depends: none. Claim: unassigned.
