---
title: Map the occurrence table only in an engine
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:19:02.162305+01:00"
---

Problem: src/habu/boot-x64.f SETTLE, (:927-929) runs OCC-INIT, (:180-192) for every x86-64 image, so each stripped x86-64 program maps the 1 MiB definition occurrence table (DEF-OCC:STATE-BYTES) at start-up and fills NDICT+1 cells no code in it reads; arm64 runs EM-DEF-OCC:LINIT only in ENGINE-START, (src/arch/arm64/boot.f:216). Acceptance: a stripped x86-64 program maps no occurrence table and carries no OCC-BAD text; an x86-64 engine's bytes are unchanged. Depends: none. Claim: unassigned.
