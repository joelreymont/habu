---
title: Store a body from pieces
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T13:17:42.829864+01:00"
closed-at: "2027-01-01T13:28:05.600555+01:00"
---

Problem: DB:PUT-BODY (src/lib/db.f:2409) takes a body as one text, so a writer holds the whole file: Maki holds 113 MB for a 50 MB job file (maki/src/store.f:504). APPEND-BYTES already writes each piece as it fills. Acceptance: one word stores a body of a stated size from the pieces its caller gives, with memory that does not grow with the body, byte for byte as PUT-BODY stores it; a source that ends early or gives too much leaves nothing stored. Depends: none. Claim: unassigned.
