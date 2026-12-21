---
title: "Say why a model reply's vector has the wrong length"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T12:48:26.135619+01:00"
---

Problem: MODEL's embedding reply parser throws a bare E-RESPONSE with no REASON when a vector's length is not MODEL-CALL:DIMS (src/lib/net/model.f READ-COMPONENT :3724 stops at the first extra component, so the received length is never counted; READ-NUMBERS :3734-3736 for a short vector; READ-BASE64 :3760 for a wrong byte length). A caller cannot tell the user what is wrong: Zen's search answers an internal error and its embedding worker logs no cause. Reproducer: Zen's test fake embedder (zen test/native-server.py:1085-1086) answering request['dimensions']+1 numbers. Acceptance: each of the three throws E-RESPONSE through REASON with the expected and the received length (count every component); a test of each. Depends: none. Claim: unassigned (Habu owner).
