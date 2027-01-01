---
title: Halt inside a JPEG and a long path
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.284841+01:00"
---

Problem: a task halted while it renders a PDF goes on to the end of one progressive JPEG image (JPEG:ROWS reads all its scans before the first row) and of one path handed to Cairo, however long the document makes them. Acceptance: TASK:HALT ends both within a bounded amount of work, or each bound is the library's and is stated beside the call. Depends: none. Claim: unassigned.
