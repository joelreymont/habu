---
title: Say which definition writer rejected on x86-64
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:32:46.525587+01:00"
closed-at: "2027-01-02T07:38:02.525536+01:00"
---

Problem: where a definition writer rejects its caller (namespace-record, alias-record, def-open, replay-record: a definition pending, no record room, an empty name, a name taken), the x86-64 kernel exits 83 and prints nothing (src/habu/kernel-x64.f SEAL-TRAP,), where arm64 prints E-SEAL-VIOLATION with the word and its reasons (src/habu/habu2.f DEFWRITE). Acceptance: each prints the same text on both machines. Depends: none. Claim: unassigned.
