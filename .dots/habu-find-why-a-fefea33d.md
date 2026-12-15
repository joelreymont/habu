---
title: Find why a long char now hides a bad signature
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T22:35:02.288680+01:00"
---

Problem: after an evaluate, TRUSTED: PG3-X ( PG3-TYPE -- n ) drop [char] ab ; is refused with E-CHAR-TOO-LONG on master 40c4f83b (Refuse a TRUSTED: body's token faults in every mode) where the engine before it refused it with E-BAD-STORED-SIGNATURE: the fault reported moved from the signature to a later token. Acceptance: the cause, where each refusal is raised and why the order changed, reported with its reproducer; a fix is a second dot. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/sig-order.
