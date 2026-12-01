---
title: Link time grows with zero buffers below a file
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:20:42.507314+01:00"
---

Problem: each file compiled after a zero BUFFER: walks /proc/self/pagemap over everything below it about four times (src/habu/linker.f COPY-BELOW, FIND-STORES), about 10 ms of CPU per compiled file per GiB of buffer (61-file build: 4.3 s user with 4 KiB, 5.2 s with 2 GiB). A pagemap read is linear in pages, holes included. Acceptance: build time does not grow with the size of a zero buffer below the files compiled. Depends: none.
