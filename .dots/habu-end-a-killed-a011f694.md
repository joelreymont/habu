---
title: "End a killed Chrome within CLOSE's limit"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:13:13.374562+01:00"
---

Problem: CHROME:CLOSE (src/lib/browser/chrome.f REAP, WAIT-KILLED, EMPTY-GROUP) can throw E-PROC-TIMEOUT 15 s after the close began: seen once, on a host with a load of 170 on 20 CPUs, with a real Chrome that had been healthy; the log does not say which of the two waits ran out or what process was still live. The cause is not known. Acceptance: the cause is named from a captured case; CLOSE of a healthy or killed Chrome ends with every process of its group gone and its directory removed, however loaded the host. Depends: none. Claim: unassigned.
