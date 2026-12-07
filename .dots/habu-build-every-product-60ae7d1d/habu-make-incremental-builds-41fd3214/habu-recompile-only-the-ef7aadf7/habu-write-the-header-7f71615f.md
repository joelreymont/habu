---
title: Write the header row REACHED-CK reads when a reached piece holds a header address
status: closed
priority: 2
issue-type: task
created-at: "2026-11-10T12:17:33.239161+02:00"
closed-at: "2026-11-10T23:38:05.289196+02:00"
close-reason: RAN-FILES+ writes the -1 row and REACHED-CK reads it on the stack; lands with the word-level stack; suite 273 of 273 and the measure green on the landing tip
---

Problem: linker.f REACHED-CK (carl-words :2234) runs in HEADER-CK before the pieces a file requests are built, so a requested piece that holds a header-data address is ENTRY-ABSENT and its flag is never read, while RAN-FILES+ (:945) walked it after it was built and took the header storers: the check requires fewer storers than the compile reached. Found by the review of xqvqnuts; no piece is flagged in today's builds. Acceptance: RAN-FILES+ appends the -1 row whenever its walk took the header data's storers (own or a walked row flagged); REACHED-CK reads the -1 alone. Files: src/habu/linker.f. Verify: file-objects. Depends: none. Ownership: carl. Claim: agent=carl workspace=.jj-ws.noindex/carl-hdrf.
