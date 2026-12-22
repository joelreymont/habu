---
title: Delete the unused VVAL band and GENR-SIG-CAP
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T20:07:31.340498+01:00"
---

Problem: src/habu/layout.f:607-608 VVAL-OFF and VSMAX 32 (claimed at src/habu/data-claims.f:72) are only cleared (VSP-CELL, src/habu/kernel-x64.f:935, src/habu/habu1.f:3119), never read; src/core/check-walk.f:6 GENR-SIG-CAP $100 is never used and its comment names a check that does not exist (/tmp/jerry-bugs/caps-A.md, 2026-12-22). Acceptance: the band and the constant are gone if nothing reads them (rg -i over src, tools, test), else their readers are named in a comment; engine converges. Depends: none. Claim: unassigned.
