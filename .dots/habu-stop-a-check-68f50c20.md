---
title: Stop a check whose skipped word moves the reader
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:55:27.819829+01:00"
---

Problem: hb --check reads on after a skipped word, taking what the interpreter reads next as unchanged; the text is read-only, but the reader's state is not: INP-CELL and INE-CELL (src/habu/layout.f:190-191), INB-CELL (:269), SOURCE-CELL (:280) and the frame head are plain data a program reaches by pointer arithmetic from its own buffer, and munmap, map-anon, mremap and mmap remap memory. A skipped word that moves INP past a backslash makes --load reject (E-MISMATCH) a program --check passes; reproducer in /tmp/jerry-kai/chk/design-inp.md. src/habu/check-run.f:82-83 states the opposite. Acceptance: --check never passes a program --load rejects through a skipped word's store into the reader's state or a remap; the reproducer is a case in test/check-run-test.f; check-run.f's header says what makes reading on sound. Depends: none. Claim: unassigned.
