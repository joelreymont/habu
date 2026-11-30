---
title: Route x86-64 OS calls through the OS seam
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.399495+01:00"
---

Problem: the shared x86-64 kernel, boot and runtime files emit Linux system calls and read Linux start-up facts directly, so no other OS can share them. Acceptance: every OS call and fact is emitted by a seam word of src/os/linux-x86-64; the builder selects the seam by the target's image format and rejects any other; no shared x86-64 file names SYS, or NR-; linux-x86-64 kernel objects and programs keep their bytes. Depends: none.
