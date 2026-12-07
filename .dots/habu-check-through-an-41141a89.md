---
title: Check through an exported does> definer
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:59:38.030874+01:00"
---

Problem: with a does> definer NN that reads only the name it makes in package P, `EXPORT P:NN` in package Q and then `Q:NN C`, --verify-only stops at the call with W-CHECK-STOPPED, though `P:NN C` is checked through. Acceptance: the exported name is judged as the word it exports, in both; a test holds it. Depends: habu-check-a-does-48257484. Claim: unassigned.
