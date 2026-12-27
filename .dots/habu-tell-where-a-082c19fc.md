---
title: "Tell where a body's bytes lie"
status: open
priority: 3
issue-type: task
created-at: "2026-12-27T09:36:27.430291+01:00"
---

Problem: a reader of a stored body copies its bytes, so Zen's sorts of texts keep the first bytes of each and read the rest again: 30,059 texts of 200 bytes take 1,873 M instructions where reading in place takes 488 M, 3,059 of 9,000 bytes 1,143 M against 448 M (Zen's src/engine/terms.f). DB:BODY-RANGE by id costs more than that cache. Acceptance: a word of DB says where a body's bytes at an offset lie in the mapped file and how many follow there, valid until the reader closes; its name is Joel's. Depends: none. Claim: unassigned.
