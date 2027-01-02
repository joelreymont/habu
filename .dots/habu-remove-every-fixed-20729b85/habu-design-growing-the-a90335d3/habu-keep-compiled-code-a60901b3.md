---
title: "Keep compiled code in a crash's core"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T08:58:25.889905+01:00"
closed-at: "2027-01-02T10:16:53.406100+01:00"
---

Problem: a Linux core leaves the code region out (MADV_DONTDUMP, since a core of a shared mapping writes every page of it), so it holds no bytes of words compiled after the boot. Acceptance: the crash handlers of both machines mark the code from CODE:START to the saved CP with MADV_DODUMP on the read-execute view before they raise the signal again, only when that CP lies in the region; a core of a crash in a compiled word disassembles it, and stays within a few MB. Depends: none. Claim: unassigned.
