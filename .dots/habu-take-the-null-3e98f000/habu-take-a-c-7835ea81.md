---
title: Take a C argument that may be NULL as nullable
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:35:56.757734+01:00"
---

Problem: FUNCTION: declares a nullable<u8> result (src/lib/ffi-abi.f:1359) but no input, so a C argument that may be NULL has no type once NULL-PTR is gone. Acceptance: FUNCTION: accepts nullable<u8> as an input, passing the cell; a load-path test passes none and some to a C function. Depends: Make nullable a built-in family.
