---
title: End a long PDF read when its task is halted
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.220537+01:00"
closed-at: "2027-01-01T14:00:19.173251+01:00"
---

Problem: no word of the PDF readers calls TASK:PAUSE, so a TASK:HALT of a task reading a hostile file waits for the whole read, and the file holds that worker. Two files: contents of 300 million spaces (300 KB of Flate); and Forms that each paint the next one twice (/X Do /X Do, 60 deep, each Form's Resources naming the next as /X, a file of 11 KB), which is 2^60 Forms, FORM-SPEC (src/lib/pdf-text.f:431) rejecting only a cycle. Where to pause: DECODE-IN's loop and RAW-EACH (src/lib/pdf.f:1080, :911), once for each piece of at most 16 KB, which every content stream, Form, CMap and font program passes through; INFLATED-ROWS (:552), once a step; DECODE-TO's sink (:640), once a chunk. Acceptance: a task reading either file ends soon after TASK:HALT, with its arenas, descriptors and font handles given back, and a page reads no slower. Depends: none. Claim: unassigned.
