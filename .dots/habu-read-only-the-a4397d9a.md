---
title: Read only the bytes no item covers in the body walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:29:06.304526+01:00"
---

Problem: CHECK-SCAN-WALK (src/core/check-walk.f) runs 20216 times on the Zen load at 7149 instructions (144.5M, profile 29 on e62ba273, before 55fc7b4d kept its addresses): it steps every byte between items to find blanks, comments and unitemized tokens, bytes the reader already split when define-word appended the items. Acceptance: a design, from the code, of what the walk reads that the reader could hand it instead, with the expected saving; then its lane. Depends: none.
