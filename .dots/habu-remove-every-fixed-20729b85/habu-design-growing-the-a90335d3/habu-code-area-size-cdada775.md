---
title: "Code area: size the region from the image to the reach"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T10:32:51.790944+01:00"
---

Problem: the region's base is text + REGION-OFF and its size REGION (35 MiB), a cap on a program's code (census /tmp/jerry-bugs/census-code-area-out.md lane L6). Acceptance: each boot takes the base from the image (Linux the region load's p_vaddr, macOS the image end, Windows ImageBase+SizeOfImage, so a carrier can no longer overlap it as Windows does not check today) and the end at the branch reach; the ELF writer lays the region from the target's text and tail; the four readers that admit a definition (checker CODE-SPACE:CEILING, habu2 NAME-ROOM and DEF-OPEN, kernel-x64 NAME-SIZE, and DEF-OPEN-BODY) test against CODE:END less the reserve a definition admitted below it may still fill, a private constant of package CODE (REGION CODE-CEILING - until REGION goes); warm = cold; commit cost of an x86-64 reach-sized region measured on Linux and Windows first (Windows maps it SEC_COMMIT today, windows boot.f:615-617). Depends: habu-code-area-habu-86b6a47a, habu-code-area-arm64-366d8dd0, habu-code-area-x86-cdc53ffd. Claim: unassigned.
