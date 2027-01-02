---
title: "Code area: size the region from the image to the reach"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T10:32:51.790944+01:00"
---

Problem: on macOS and Windows the code region's base is text + REGION-OFF and its size REGION (35 MiB), a cap on a program's code (Linux takes both from the image's own program header, src/os/linux/elf.f PT-CODE-REGION and REACH-END). Acceptance: each boot takes the base from the image (macOS the image end, Windows ImageBase+SizeOfImage, so a carrier can no longer overlap it as Windows does not check today: nothing reads src/arch/x86-64/icode.f CODE-CAP-BYTES) and the end at the branch reach; REGION, REGION-OFF and src/arch/arm64/icode.f REGION-CHECK go; warm = cold; commit cost of an x86-64 reach-sized region measured on Windows first (Windows maps it SEC_COMMIT today, src/os/windows-x86-64/boot.f CODE-REGION,). Depends: none. Claim: unassigned.
