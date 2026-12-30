---
title: "Stage a ZIP's new members on disk"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:09:22.816403+01:00"
closed-at: "2026-12-30T05:56:25.821506+01:00"
close-reason: "ZIP's new members go to an unnamed file and names are looked up; landed with this commit"
---

Problem: an archive opened by ZIP:EDIT holds every byte REPLACE, REPLACE-WITH and ADD stage in memory until COMMIT (src/lib/zip.f REPLACE-COPY, REPLACE-FILL, ADD-COPY through COPY-IN, and PACK's deflated copy), so writing a workbook or an unpacked archive costs its whole size in memory, on top of what the caller holds. Each ADD also compares its name with every one added before (STAGED?, ADDED-TAIL) and with every kept member, whose name it decodes into the archive's arena each time (HELD?): 100,000 empty files took 43 s, and a file of 23 KB can ask for them. Joel, 30 December 2026: "why are we reading whole files into memory? we shoukd process files using buffers instead". Acceptance: what is staged lies in the archive's own temporary file and COMMIT copies it through its fixed buffer, so an archive given 1 GB holds no more memory than one given 1 MB; adding a file costs the same however many are there; no public word changes its stack effect, its result or its errors, and the archives written are byte for byte the same. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-zip.
