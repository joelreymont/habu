---
title: Type a codegen buffer
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:50:25.091365+01:00"
---

Problem: a CODEGEN:BUFFER descriptor is any `^n` (src/lib/codegen.f:45-46), cast to its storage cell (CB-HEAD :19), so `variable V 5 V ! V CODEGEN:CONTENTS` reads 5 as the text's storage: a pointer the checker admits that names no memory (goal 3e98f000). Acceptance: BUFFER's child answers an opaque type only codegen.f makes, the cast is gone, and that program is rejected at load; the callers' signatures (about 7 in Habu, 6 SAP test files) name the type. Depends: 4e04346b's codegen step (Keep a codegen buffer in a vector). Claim: unassigned.
