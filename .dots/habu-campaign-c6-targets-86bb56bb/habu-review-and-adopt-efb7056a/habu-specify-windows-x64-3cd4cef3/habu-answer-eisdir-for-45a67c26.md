---
title: Answer EISDIR for a Windows read of a directory
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T20:42:27.815894+01:00"
closed-at: "2026-12-08T10:02:41.048815+01:00"
close-reason: "stale: no longer applies"
---

Problem: the Windows kernel's READ row (src/os/windows-x86-64/rows.f READ-ROW) answers every ReadFile failure but a broken pipe as EIO, so a read of a directory open-rd opened gives EIO, not EISDIR (21), and include.f:1636's not-a-directory help never shows on Windows (inferred from the code, not run). Acceptance: on pulsar, a read of a directory open-rd opened answers EISDIR, as Linux does, and loading a directory as a source shows the help Linux shows. Depends: the Windows engine line (Give a Windows engine its file primitives). Claim: unassigned.
