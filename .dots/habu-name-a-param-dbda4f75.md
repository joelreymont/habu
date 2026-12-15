---
title: Name a parameter as a parameter in OData call errors
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T19:04:14.253221+01:00"
---

Problem: CALL-ARGS and CALL-BODY (src/lib/odata/response.f) reject a parameter value of the wrong type, or over its MaxLength (046904fe), with the error WIRE-ENTITY raises for an entity's member, so the message says member `Note` for an operation's parameter Note (found by the parameter MaxLength lane). Acceptance: a rejection from CALL-ARGS or CALL-BODY names a parameter as a parameter, with the operation's name; WIRE-ENTITY's messages unchanged; the odata suite's expected messages updated where they name parameters; the odata suite and file-objects pass. Depends: none.
