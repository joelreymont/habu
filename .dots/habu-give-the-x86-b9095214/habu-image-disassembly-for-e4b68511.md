---
title: Image disassembly for x86-64
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.348827+01:00"
---

Problem: tools/imagedisasm.f disassembles images for arm64 only, where tools/code-dump-core.f already picks its decoder by arch. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: imagedisasm.f picks its decoder by the image's target and its test covers an x86-64 image. Depends: none. Claim: unassigned.
